{-|
Module      : KMonad.Model.Sluice
Description : The component that provides pausing functionality
Copyright   : (c) David Janssen, 2019
License     : MIT
Maintainer  : janssen.dhj@gmail.com
Stability   : experimental
Portability : portable

For certain KMonad operations we need to be able to pause and resume processing
of events. This component provides the ability to temporarily pause processing,
and then resume processing and return all events that were caught while paused.

-}
module KMonad.Model.Sluice
  ( Sluice
  , mkSluice
  , block
  , unblock
  , pull
  )
where

import KMonad.Prelude

import KMonad.Keyboard

import KMonad.Model.EventSrc

--------------------------------------------------------------------------------
-- $env

-- | The 'Sluice' environment.
--
-- NOTE: 'Sluice' has no internal multithreading, i.e. its 'pull' action will
-- never be interrupted, therefore we can simply use 'IORef' and sidestep all
-- the STM complications.
data Sluice = Sluice
  { eventSrc  :: EventSrc IO      -- ^ Where we get our 'KeyEvent's from
  , buffer    :: IORef SluiceState
  }

-- Events are stored newest first until the outermost block is released.
data SluiceState = SluiceState !Int ![KeyEvent]

unblockState :: SluiceState -> (SluiceState, [KeyEvent])
unblockState (SluiceState 1 es) = (SluiceState 0 [], reverse es)
unblockState (SluiceState n es) = (SluiceState (n - 1) es, [])

-- | Create a new 'Sluice' environment
mkSluice' :: MonadUnliftIO m => EventSrc m -> m Sluice
mkSluice' s = withRunInIO $ \u -> do
  Sluice (unliftESrc u s) <$> newIORef (SluiceState 0 [])

-- | Create a new 'Sluice' environment, but do so in a ContT context
mkSluice :: MonadUnliftIO m => EventSrc m -> ContT r m Sluice
mkSluice = lift . mkSluice'


--------------------------------------------------------------------------------
-- $op
--
-- The following code deals with simple operations on the environment, like
-- blocking and unblocking the sluice.

-- | Increase the block-count by 1
block :: HasLogFunc e => Sluice -> RIO e ()
block s = do
  SluiceState n es <- readIORef (buffer s)
  writeIORef (buffer s) $! SluiceState (n + 1) es
  logDebug $ "Block level set to: " <> display (n + 1)

-- | Release one block. The caller replays the returned events via Dispatch.
unblock :: HasLogFunc e => Sluice -> RIO e [KeyEvent]
unblock s = do
  (updated@(SluiceState n _), events) <- unblockState <$> readIORef (buffer s)
  writeIORef (buffer s) updated
  if n == 0
    then logDebug $ "Unblocking input stream, " <>
      if null events
      then "no stored events"
      else "rerunning:\n" <> (display . unlines . map textDisplay $ events)
    else logDebug $ "Block level set to: " <> display n
  pure events


--------------------------------------------------------------------------------
-- $loop
--
-- The following code deals with how a 'Sluice' fits into the KMonad pull-chain.
-- As long as we are blocked, we do not return any events, but keep storing them
-- internally. When we are unblocked, events simply pass through.


-- | Try to read from the Sluice, if we are blocked, store the event internally
-- and return Nothing. If we are unblocked, return Just the KeyEvent.
pull :: HasLogFunc e => Sluice -> EventSrc (RIO e)
{-# INLINE pull #-}
pull s@Sluice{eventSrc = EventSrc{tryESrc, postESrc}} = EventSrc
  { tryESrc = tryESrc
  , postESrc = liftIO . postESrc >=> maybe (pure Nothing) step
  }
 where
  step e = do
    readIORef (buffer s) >>= \case
      SluiceState 0 _ -> pure $ Just e
      SluiceState n es -> do
        let stored = e:es
        writeIORef (buffer s) $! SluiceState n stored
        let xs = map ((" - " <>) . textDisplay) stored
        logDebug . display . unlines $ "Storing event, current store: ":xs
        pure Nothing

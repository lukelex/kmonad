{-# LANGUAGE CPP #-}
{-|
Module      : KMonad.Model.Hooks
Description : Component for handling hooks
Copyright   : (c) David Janssen, 2019
License     : MIT
Maintainer  : janssen.dhj@gmail.com
Stability   : experimental
Portability : portable

Part of the KMonad deferred-decision mechanics are implemented using hooks,
which will call predicates and actions on future keypresses and/or timer events.
The 'Hooks' component is the concrete implementation of this functionality.

In the sequencing of components, this happens second, right after the
'KMonad.App.Dispatch.Dispatch' component.

-}
module KMonad.Model.Hooks
  ( Hooks
  , mkHooks
  , withCaptureTime
  , registerTap
  , pull
  , register
  )
where

import KMonad.Prelude

import Data.Time.Clock.System
import Data.Unique
#ifndef mingw32_HOST_OS
import Control.Concurrent (rtsSupportsBoundThreads)
import qualified GHC.Event as Event
#endif

import KMonad.Model.Action hiding (register, registerTap)
import qualified KMonad.Model.Dispatch as D
import GHC.Clock (getMonotonicTimeNSec)
import qualified RIO.Map as Map
import qualified RIO.Seq as Seq
import KMonad.Model.EventSrc
import KMonad.Keyboard
import KMonad.Util


--------------------------------------------------------------------------------
-- $hooks



-- -- | A 'Hook' contains the 'KeyPred' and 'Callback'
-- newtype Hook = Hook (KeyPred, Callback IO)
-- makeWrapped ''Hook

-- -- | Create a new 'Hook' value
-- mkHook :: MonadUnliftIO m => KeyPred -> Callback m -> m Hook
-- mkHook p c = withRunInIO $ \u -> pure $ Hook (p, (u . c))

--------------------------------------------------------------------------------
-- $env

data Entry = Entry
  { _time  :: SystemTime
  , _captured :: Maybe Word64
  , _eHook :: Hook IO
  }
makeLenses ''Entry

instance HasHook Entry IO where hook = eHook

-- Unique tags increase in registration order. Several callbacks can act
-- on the same release; hash traversal would reorder them as tags change.
type Store = Map Unique Entry

-- | The 'Hooks' environment that is required for keeping track of all the
-- different targets and callbacks.
data Hooks = Hooks
  { eventSrc    :: EventSrc IO   -- ^ Where we get our events from
  , _injectTmr  :: TVar (Seq.Seq Unique)
  , _hooks      :: TVar Store    -- ^ Store of hooks
  , timeline    :: Maybe Timeline
  }

-- The input loop owns this clock. Only tap decisions use it; macro pauses
-- and other asynchronous hooks retain their normal wall-time semantics.
data Timeline = Timeline
  { cursor :: IORef (Maybe Word64)
  , timers :: TVar (Map (Word64, Unique) (TVar Bool))
  , undecided :: TVar (Maybe Word64)
  , replay :: D.Dispatch
  }
makeLenses ''Hooks

withCaptureTime :: MonadIO m => D.Dispatch -> TVar (Maybe Word64) -> Hooks -> m Hooks
withCaptureTime d barrier hs = do
  clock <- Timeline <$> newIORef Nothing <*> newTVarIO Map.empty <*> pure barrier <*> pure d
  pure hs { timeline = Just clock }

-- | Create a new 'Hooks' environment which reads events from the provided action
mkHooks' :: MonadUnliftIO m => EventSrc m -> m Hooks
mkHooks' s = withRunInIO $ \u -> do
  itr <- newTVarIO Seq.empty
  hks <- newTVarIO Map.empty
  pure $ Hooks (unliftESrc u s) itr hks Nothing

-- | Create a new 'Hooks' environment, but as a 'ContT' monad to avoid nesting
mkHooks :: MonadUnliftIO m => EventSrc m -> ContT r m Hooks
mkHooks = lift . mkHooks'

-- | Convert a hook in some UnliftIO monad into an IO version, to store it in Hooks
ioHook :: MonadUnliftIO m => Hook m -> m (Hook IO)
ioHook h = withRunInIO $ \u -> do

  t <- case _hTimeout h of
    Nothing -> pure Nothing
    Just t' -> pure . Just $ Timeout (t'^.delay) (u (_action t'))
  let f e = u $ _keyH h e
  pure $ Hook t f


--------------------------------------------------------------------------------
-- $op
--
-- The following code deals with simple operations on the environment, like
-- inserting and removing hooks.

-- | Insert a hook, along with the current time, into the store
register :: (HasLogFunc e)
  => Hooks
  -> Hook (RIO e)
  -> RIO e ()
register hs h = do
  -- Insert an entry into the store
  tag <- liftIO newUnique
  e   <- Entry <$> liftIO getSystemTime <*> pure Nothing <*> ioHook h
  atomically $ modifyTVar' (hs^.hooks) (Map.insert tag e)
  -- Keep the action in the store; the timer only needs its tag and shared TVars.
  case h^.hTimeout of
    Nothing -> logDebug $ "Registering untimed hook: " <> display (hashUnique tag)
    Just t' -> do
      logDebug $ "Registering " <> display (t'^.delay)
              <> "ms hook: " <> display (hashUnique tag)
      liftIO $ scheduleTimeout (hs^.hooks) (hs^.injectTmr) tag (1000 * fromIntegral (t'^.delay))

registerTap :: HasLogFunc e => Hooks -> Hook (RIO e) -> RIO e ()
registerTap hs h = case (timeline hs, h^.hTimeout) of
  (Just clock, Just t) -> readIORef (cursor clock) >>= \case
    Nothing -> register hs h
    Just start -> do
      tag <- liftIO newUnique
      entry <- Entry <$> liftIO getSystemTime <*> pure (Just start) <*> ioHook h
      now <- (`div` 1000000) <$> liftIO getMonotonicTimeNSec
      let end = start + fromIntegral (max 0 (t^.delay))
          remaining = end - min end now
      flag <- registerDelay (fromIntegral remaining * 1000)
      atomically $ do
        modifyTVar' (hs^.hooks) (Map.insert tag entry)
        modifyTVar' (timers clock) (Map.insert (end,tag) flag)
  _ -> register hs h

scheduleTimeout :: TVar Store -> TVar (Seq.Seq Unique) -> Unique -> Int -> IO ()
scheduleTimeout store queue tag micros
#ifndef mingw32_HOST_OS
  -- The timer manager runs callbacks on a shared thread. Never wait there
  -- for a previous notification to be consumed by pull.
  | rtsSupportsBoundThreads && micros > 0 = do
      manager <- Event.getSystemTimerManager
      void $ Event.registerTimeout manager micros notify
#endif
  -- Keep zero-delay hooks asynchronous, including when invoked by a hook.
  | otherwise = void $ async (threadDelay micros >> notify)
  where
    -- Consumed tags are never reused. A concurrent removal after this
    -- check is harmless: takeHook still claims the entry atomically.
    notify = do
      active <- readTVarIO store
      when (Map.member tag active) $ atomically $ modifyTVar' queue (Seq.|> tag)

-- One transactional read on the common path where no timer is ready.
tryTimeout :: TVar (Seq.Seq Unique) -> STM (Maybe Unique)
{-# INLINE tryTimeout #-}
tryTimeout queue = do
  entries <- readTVar queue
  case Seq.viewl entries of
    Seq.EmptyL -> pure Nothing
    tag Seq.:< rest -> writeTVar queue rest $> Just tag

-- | Claim the hook atomically so only one consumer can run it.
takeHook :: TVar Store -> Unique -> STM (Maybe Entry)
takeHook store tag = do
  entries <- readTVar store
  case Map.lookup tag entries of
    Nothing -> pure Nothing
    Just entry -> do
      writeTVar store $! Map.delete tag entries
      pure (Just entry)

-- | Run timeout action of hook and remove it from the store
runTimeout :: (HasLogFunc e)
  => Hooks
  -> Unique
  -> RIO e ()
runTimeout hs tag = do
  e <- atomically $ takeHook (hs^.hooks) tag
  case e of
    Nothing ->
      logDebug $ "Hook timeout ignored (already triggered): " <> display (hashUnique tag)
    Just e' -> do
      logDebug $ "Handling timeout of hook: " <> display (hashUnique tag)
      case e' ^. hTimeout of
        Just t  -> liftIO (t ^. action)
        Nothing -> error "runTimeout: received a timer for an untimed hook"


--------------------------------------------------------------------------------
-- $run
--
-- The following code deals with how we check hooks against incoming events, and
-- how this updates the 'Hooks' environment.

-- | Run the function stored in a Hook on the event and the elapsed time
runEntry :: HasLogFunc e => SystemTime -> KeyEvent -> Unique -> Entry -> RIO e Catch
{-# INLINE runEntry #-}
runEntry t e k v = do
  logDebug $ "Hook " <> display (hashUnique k) <> ":"
  let duration = case (v^.captured, captureTime e) of
        (Just start,Just end) -> fromIntegral (end - min end start)
        _ -> (v^.time) `tDiff` t
  liftIO $ (v^.keyH) $ Trigger duration e

-- | Run all hooks on the current event and reset the store
runHooks :: (HasLogFunc e)
  => Hooks
  -> KeyEvent
  -> RIO e (Maybe KeyEvent)
{-# INLINE runHooks #-}
runHooks hs e = do
  for_ (timeline hs) $ \clock -> do
    writeIORef (cursor clock) (captureTime e)
    -- The entire hook snapshot is consumed by this event. Renewed hooks
    -- install their own deadlines using the remaining logical duration.
    active <- readTVarIO (timers clock)
    unless (Map.null active) $ atomically $ writeTVar (timers clock) Map.empty
  logDebug $ "Running hooks for event: " <> display e
  -- An empty snapshot needs no transaction. Otherwise claim the current
  -- store atomically, including any hooks registered since the snapshot.
  snapshot <- readTVarIO (hs^.hooks)
  result <- if Map.null snapshot
    then pure NoCatch
    else do
      m <- atomically $ swapTVar (hs^.hooks) Map.empty
      now <- liftIO getSystemTime
      -- Sequence every callback in registration order, even after a Catch.
      let step k v = liftA2 (<>) (runEntry now e k v)
      -- The common single release hook needs no Catch aggregation.
      case Map.size m of
        1 -> maybe (pure NoCatch) (uncurry (runEntry now e)) (Map.lookupMin m)
        _ -> Map.foldrWithKey step (pure NoCatch) m
  logDebug "Done running Hooks"
  pure $ case result of
    Catch   -> Nothing
    NoCatch -> Just e


--------------------------------------------------------------------------------
-- $loop
--
-- The following code deals with how to use the 'Hooks' component as part of a
-- pull-chain. It contains logic for how to try to pull events from upstream and
-- check them against the hooks, and for how to keep stepping until an unhandled
-- event comes through.

-- | Pull 1 event from the '_eventSrc'. If that action is not caught by any
-- callback, then return it (otherwise return Nothing). At the same time, keep
-- reading the timer-cancellation inject point and handle any cancellation as it
-- comes up.
pull :: (HasLogFunc e)
  => Hooks                  -- ^ The 'Hooks' environment
  -> EventSrc (RIO e)       -- ^ An action that returns perhaps the next event
{-# INLINE pull #-}
pull h@Hooks{eventSrc = EventSrc{tryESrc, postESrc}} = EventSrc
  { -- Handle any timer event first, and then try to read from the source
    tryESrc = tryTimeout (h^.injectTmr) >>= \case
      Just tag -> pure (Left tag)
      Nothing -> case timeline h of
        Nothing -> Right <$> tryESrc
        Just clock -> (Right <$> tryESrc) `orElse` (Left <$> idleTimeout clock)

  -- Keep taking and cancelling timers until we encounter a key event, then run
  -- the hooks on that event.
  , postESrc = \case
    Left t -> do
      for_ (timeline h) $ \clock -> writeIORef (cursor clock) Nothing
      runTimeout h t $> Nothing
    Right e -> liftIO (postESrc e) >>= maybe (pure Nothing) process
  }
  where
    -- A release may already be queued when a buffered press finally reaches
    -- the keymap. Compare capture times before consulting the wall timer.
    process e = case (timeline h,captureTime e) of
      (Just clock,Just time') -> do
        active <- readTVarIO (timers clock)
        due <- if Map.null active then pure Nothing else
          atomically $ takeDeadline clock (\end _ -> pure (end <= time'))
        case due of
          Nothing -> runHooks h e
          Just tag -> do
            writeIORef (cursor clock) Nothing
            D.beforeEvent (replay clock) e (runTimeout h tag)
            pure Nothing
      _ -> runHooks h e

idleTimeout :: Timeline -> STM Unique
idleTimeout clock = do
  tag <- takeDeadline clock $ \end flag -> do
    first <- readTVar (undecided clock)
    if maybe False (< end) first then pure False else readTVar flag
  maybe retrySTM pure tag

takeDeadline :: Timeline -> (Word64 -> TVar Bool -> STM Bool) -> STM (Maybe Unique)
takeDeadline clock test = do
  entries <- readTVar (timers clock)
  case Map.minViewWithKey entries of
    Nothing -> pure Nothing
    Just (((end,tag),flag),rest) -> do
      due <- test end flag
      if due then writeTVar (timers clock) rest $> Just tag else pure Nothing

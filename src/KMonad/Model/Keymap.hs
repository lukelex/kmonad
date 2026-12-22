{-|
Module      : KMonad.Model.Keymap
Description : Implementation of mapping key-presses to button actions
Copyright   : (c) David Janssen, 2019
License     : MIT
Maintainer  : janssen.dhj@gmail.com
Stability   : experimental
Portability : portable

In KMonad we handle all releases (and some other actions) via callback
mechanisms. It is the button-presses that get handled through a keymap. It is
the 'Keymap' component that manages the keymap state and ensures that
incoming events are mapped to

-}
module KMonad.Model.Keymap
  ( Keymap
  , mkKeymap
  , mkKeymapWithRules
  , layerOp
  , lookupKey
  , topLayer
  )
where


import KMonad.Prelude

import KMonad.Model.Action hiding (layerOp)
import KMonad.Model.Button
import KMonad.Keyboard
import KMonad.Model.BEnv
import qualified KMonad.Model.LayerRules as Rules

import qualified KMonad.Util.LayerStack as Ls
import qualified RIO.HashMap as M
import qualified RIO.HashSet as S

--------------------------------------------------------------------------------
-- $env
--


-- A lock preserves the overlay's position when a hold ends. Remember
-- whether an ordinary push still needs it when the lock is removed.
data Lock = LockedOnly | AlsoPushed

-- | The 'Keymap' environment containing the current keymap
--
-- The stack shares the configured buttons with AppCfg. Only bindings that
-- have been looked up need mutable switch state, keyed by layer and keycode.
data Keymap = Keymap
  { _stack    :: IORef (LMap Button)
  , _baseL    :: IORef LayerTag
  , _bindings :: IORef (M.HashMap (LayerTag, Keycode) BEnv)
  , _derived :: Rules.Rules
  , _explicit :: IORef [LayerTag]
  , _locks :: IORef (M.HashMap LayerTag Lock)
  }
makeClassy ''Keymap

topLayer :: MonadIO m => Keymap -> m LayerTag
topLayer h = do
  m <- readIORef (h^.stack)
  maybe (readIORef (h^.baseL)) pure (listToMaybe (m^.Ls.stack))

-- | Create a 'Keymap' from a 'Keymap' of uninitialized 'Button's and a
-- tag indicating which layer should start as the base.
mkKeymap :: MonadUnliftIO m => LayerTag -> LMap Button -> ContT r m Keymap
mkKeymap = mkKeymapWithRules Rules.none

mkKeymapWithRules :: MonadUnliftIO m => Rules.Rules -> LayerTag -> LMap Button -> ContT r m Keymap
mkKeymapWithRules rules n m = lift $ do
  -- Build the immutable lookup table before the first key arrives.
  initial <- evaluate m
  Keymap <$> newIORef (initial & Ls.stack %~ Rules.derive rules n)
         <*> newIORef n <*> newIORef M.empty <*> pure rules <*> newIORef (initial^.Ls.stack)
         <*> newIORef M.empty


--------------------------------------------------------------------------------
-- $op
--
-- The following code describes how we add and remove layers from the
-- 'Keymap'.

-- | Print a header message followed by an enumeration of the layer-stack
debugReport :: HasLogFunc e => Keymap -> Utf8Builder -> RIO e ()
debugReport h hdr = do
  st <- view Ls.stack <$> readIORef (h^.stack)
  let ub = foldMap (\(i, n) -> " "  <> display i
                            <> ". " <> display n <> "\n")
             (zip ([1..] :: [Int]) st)
  ls <- readIORef (h^.baseL)
  logDebug $ hdr <> "\n" <> ub <> "Base-layer: " <> display ls <> "\n"

-- | Popping an inactive layer is a logged no-op; unknown layers are errors.
layerOp :: (HasLogFunc e)
  => Keymap -- ^ The 'Keymap' environment
  -> LayerOp      -- ^ The 'LayerOp' to perform
  -> RIO e ()     -- ^ The resulting action
layerOp h operation = do
  layers <- readIORef (h^.stack)
  direct <- readIORef (h^.explicit)
  pinned <- readIORef (h^.locks)
  let refresh updated = do
        base <- readIORef (h^.baseL)
        writeIORef (h^.explicit) (updated^.Ls.stack)
        writeIORef (h^.stack) $! updated & Ls.stack %~ Rules.derive (h^.derived) base
      original = layers & Ls.stack .~ direct
      push n = either throwIO refresh (Ls.pushLayer n original)
      pop n = case Ls.popLayer n original of
        Left (Ls.LayerNotOnStack _) ->
          debugReport h $ "WARNING: Tried popping layer that was not on stack " <> display n
        Left err -> throwIO err
        Right updated -> do
          refresh updated
          debugReport h $ "Popped layer from stack: " <> display n
      save updated = writeIORef (h^.locks) $! updated
  case operation of
    PushLayer n -> do
      push n
      when (M.member n pinned) $ save (M.insert n AlsoPushed pinned)
      debugReport h $ "Pushed layer to stack: " <> display n
    PopLayer n -> case M.lookup n pinned of
      Nothing -> pop n
      Just _ -> save (M.insert n LockedOnly pinned)
    SetBaseLayer n -> do
      unless (S.member n (layers^.Ls.maps)) $ throwIO (Ls.LayerDoesNotExist n)
      writeIORef (h^.baseL) n
      refresh original
      debugReport h $ "Set base layer to: " <> display n
    ToggleLock target -> for_ (target <|> listToMaybe (layers^.Ls.stack)) $ \n ->
      case M.lookup n pinned of
        Nothing -> do
          let pushed = n `elem` direct
          unless pushed (push n)
          save (M.insert n (if pushed then AlsoPushed else LockedOnly) pinned)
          debugReport h $ "Locked layer: " <> display n
        Just reason -> do
          case reason of
            LockedOnly -> pop n
            AlsoPushed -> pure ()
          save (M.delete n pinned)
          debugReport h $ "Unlocked layer: " <> display n


--------------------------------------------------------------------------------
-- $run
--
-- How we use the 'Keymap' to handle events.

-- | Lookup the 'BEnv' currently mapped to the key press.
lookupKey :: MonadIO m
  => Keymap   -- ^ The 'Keymap' to lookup in
  -> Keycode        -- ^ The 'Keycode' to lookup
  -> m (Maybe BEnv) -- ^ The resulting action
{-# INLINE lookupKey #-}
lookupKey h c = liftIO $ do
  m <- readIORef $ h^.stack
  f <- readIORef $ h^.baseL

  cached <- readIORef (h^.bindings)
  let go [] = lookupIn f (pure Nothing)
      go (n:ns) = lookupIn n (go ns)
      lookupIn n fallback = case M.lookup k cached of
        Just b -> pure (Just b)
        Nothing -> case M.lookup k (m^.Ls.items) of
          Nothing -> fallback
          Just button -> Just <$> initializeBinding h k button
        where k = (n, c)
  go (m^.Ls.stack)

-- A concurrent lookup may have installed the binding since our cache read.
-- Always return the winning environment so both callers share switch state.
initializeBinding :: Keymap -> (LayerTag, Keycode) -> Button -> IO BEnv
initializeBinding h k@(_, c) button = do
  candidate <- initBEnv button c
  atomicModifyIORef' (h^.bindings) $ \bs -> case M.lookup k bs of
    Just existing -> (bs, existing)
    Nothing -> (M.insert k candidate bs, candidate)

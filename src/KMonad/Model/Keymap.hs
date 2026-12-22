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

import qualified KMonad.Util.LayerStack as Ls
import qualified RIO.HashMap as M
import qualified RIO.HashSet as S

--------------------------------------------------------------------------------
-- $env
--


-- | The 'Keymap' environment containing the current keymap
--
-- The stack shares the configured buttons with AppCfg. Only bindings that
-- have been looked up need mutable switch state, keyed by layer and keycode.
data Keymap = Keymap
  { _stack    :: IORef (LMap Button)
  , _baseL    :: IORef LayerTag
  , _bindings :: IORef (M.HashMap (LayerTag, Keycode) BEnv)
  }
makeClassy ''Keymap

topLayer :: MonadIO m => Keymap -> m LayerTag
topLayer h = do
  m <- readIORef (h^.stack)
  maybe (readIORef (h^.baseL)) pure (listToMaybe (m^.Ls.stack))

-- | Create a 'Keymap' from a 'Keymap' of uninitialized 'Button's and a
-- tag indicating which layer should start as the base.
mkKeymap' :: MonadUnliftIO m
  => LayerTag    -- ^ The initial base layer
  -> LMap Button -- ^ The keymap of 'Button's
  -> m Keymap
mkKeymap' n m = do
  -- Build the immutable lookup table before the first key arrives.
  initial <- evaluate m
  Keymap <$> newIORef initial <*> newIORef n <*> newIORef M.empty

-- | Create a 'Keymap' but do so in the context of a 'ContT' monad to ease nesting.
mkKeymap :: MonadUnliftIO m => LayerTag -> LMap Button -> ContT r m Keymap
mkKeymap n = lift . mkKeymap' n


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

data LayerChange
  = Pushed LayerTag !(LMap Button)
  | Popped LayerTag !(LMap Button)
  | SetBase LayerTag

applyLayerOp :: LayerOp -> LMap Button -> Either (Ls.LayerStackError LayerTag) LayerChange
applyLayerOp operation layers = case operation of
  PushLayer n -> Pushed n <$> Ls.pushLayer n layers
  PopLayer n -> Popped n <$> Ls.popLayer n layers
  SetBaseLayer n
    | S.member n (layers^.Ls.maps) -> Right (SetBase n)
    | otherwise -> Left (Ls.LayerDoesNotExist n)

-- | Popping an inactive layer is a logged no-op; unknown layers are errors.
layerOp :: (HasLogFunc e)
  => Keymap -- ^ The 'Keymap' environment
  -> LayerOp      -- ^ The 'LayerOp' to perform
  -> RIO e ()     -- ^ The resulting action
layerOp h operation = do
  layers <- readIORef (h^.stack)
  case applyLayerOp operation layers of
    Left (Ls.LayerNotOnStack n) ->
      debugReport h $ "WARNING: Tried popping layer that was not on stack " <> display n
    Left e -> throwIO e
    Right (Pushed n updated) -> do
      writeIORef (h^.stack) updated
      debugReport h $ "Pushed layer to stack: " <> display n
    Right (Popped n updated) -> do
      writeIORef (h^.stack) updated
      debugReport h $ "Popped layer from stack: " <> display n
    Right (SetBase n) -> do
      writeIORef (h^.baseL) n
      debugReport h $ "Set base layer to: " <> display n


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

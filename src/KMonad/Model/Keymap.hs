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
  , layerStatus
  , setFocus
  , setMouse
  , notePress
  , counts
  , replaceBindings
  , baseLayer
  , commitShots
  )
where


import KMonad.Prelude

import KMonad.Model.Action hiding (layerOp)
import KMonad.Model.Button
import KMonad.Keyboard
import KMonad.Model.BEnv
import qualified KMonad.Model.LayerRules as Rules
import qualified KMonad.Model.OneShot as Shot
import GHC.Clock (getMonotonicTimeNSec)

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
  , _shots :: Maybe (IORef Shot.Shots)
  , _focusLayer :: IORef (Maybe LayerTag)
  , _mouseLayer :: IORef (Maybe LayerTag)
  , _counts :: IORef (Maybe (M.HashMap Keycode Int))
  }
makeClassy ''Keymap

topLayer :: MonadIO m => Keymap -> m LayerTag
topLayer h = do
  expireShots h
  m <- readIORef (h^.stack)
  maybe (readIORef (h^.baseL)) pure (listToMaybe (m^.Ls.stack))

-- | Create a 'Keymap' from a 'Keymap' of uninitialized 'Button's and a
-- tag indicating which layer should start as the base.
mkKeymap :: MonadUnliftIO m => LayerTag -> LMap Button -> ContT r m Keymap
mkKeymap = mkKeymapWithRules Rules.none False

mkKeymapWithRules :: MonadUnliftIO m => Rules.Rules -> Bool -> LayerTag -> LMap Button -> ContT r m Keymap
mkKeymapWithRules rules enabled n m = lift $ do
  -- Build the immutable lookup table before the first key arrives.
  initial <- evaluate m
  Keymap <$> newIORef (initial & Ls.stack %~ Rules.derive rules n)
         <*> newIORef n <*> newIORef M.empty <*> pure rules <*> newIORef (initial^.Ls.stack)
         <*> newIORef M.empty
         <*> (if enabled then Just <$> newIORef Shot.initial else pure Nothing)
         <*> newIORef Nothing
         <*> newIORef Nothing
         <*> newIORef Nothing

baseLayer :: MonadIO m => Keymap -> m LayerTag
baseLayer h = readIORef (h^.baseL)

-- Only called by the input loop. Existing release hooks retain their
-- original BEnv; future lookups must never reuse its mutable switch.
replaceBindings :: MonadIO m => Keymap -> LMap Button -> m Bool
replaceBindings h replacement = do
  old <- readIORef (h^.stack)
  if old^.Ls.maps /= replacement^.Ls.maps
    then pure False
    else do
      writeIORef (h^.stack) $! replacement & Ls.stack .~ (old^.Ls.stack)
      writeIORef (h^.bindings) M.empty
      pure True

setFocus :: MonadIO m => Keymap -> Maybe LayerTag -> m ()
setFocus h target = do
  writeIORef (h^.focusLayer) target
  refreshStack h

setMouse :: MonadIO m => Keymap -> Maybe LayerTag -> m ()
setMouse h target = writeIORef (h^.mouseLayer) target >> refreshStack h

-- Run once before dispatch replay. A transparent position resumes typing.
notePress :: MonadIO m => Keymap -> Keycode -> m ()
notePress h code = do
  readIORef (h^.mouseLayer) >>= mapM_ (\n -> do
    layout <- readIORef (h^.stack)
    unless (M.member (n,code) (layout^.Ls.items)) (setMouse h Nothing))
  readIORef (h^.counts) >>= mapM_ (\table -> do
    let updated = M.insertWith (+) code 1 table
    updated `seq` writeIORef (h^.counts) (Just updated))

-- One-shot overlays are separate from ordinary pushes and locks. Rebuild
-- only when the set or priority changes, including on lazy idle expiry.
refreshStack :: MonadIO m => Keymap -> m ()
refreshStack h = do
  base <- readIORef (h^.baseL)
  direct <- readIORef (h^.explicit)
  extra <- maybe (pure []) (fmap Shot.layers . readIORef) (h^.shots)
  focus <- automaticLayers h
  modifyIORef' (h^.stack) (Ls.stack .~ effectiveLayers h base direct extra focus)

automaticLayers :: MonadIO m => Keymap -> m [LayerTag]
automaticLayers h = catMaybes <$> traverse readIORef [h^.mouseLayer,h^.focusLayer]

effectiveLayers :: Keymap -> LayerTag -> [LayerTag] -> [LayerTag] -> [LayerTag] -> [LayerTag]
effectiveLayers h base direct extra focus = Rules.derive (h^.derived) base active
  where
    overlays = if null extra then direct else extra <> filter (`notElem` extra) direct
    active = foldl' add overlays focus
    add xs n | n /= base && n `notElem` xs = xs <> [n]
             | otherwise = xs

-- Panel sampling runs outside the input loop. Expire a copy of the shots;
-- writing back here could overwrite a concurrent key press.
layerStatus :: MonadIO m => Keymap -> m (LayerTag, [LayerTag], [LayerTag])
layerStatus h = do
  base <- readIORef (h^.baseL)
  direct <- readIORef (h^.explicit)
  pinned <- readIORef (h^.locks)
  current <- case h^.shots of
    Nothing -> pure Shot.initial
    Just ref -> Shot.expire <$> clock <*> readIORef ref
  focus <- automaticLayers h
  let active = effectiveLayers h base direct (Shot.layers current) focus
      locked n = M.member n pinned || n `elem` Shot.lockedLayers current
  pure (base, active, filter locked active)

clock :: MonadIO m => m Word64
clock = (`div` 1000000) <$> liftIO getMonotonicTimeNSec

storeShots :: MonadIO m => Keymap -> IORef Shot.Shots -> Shot.Shots -> Shot.Shots -> m ()
storeShots h ref old next = do
  writeIORef ref $! next
  when (Shot.layers old /= Shot.layers next) (refreshStack h)

{-# INLINE expireShots #-}
expireShots :: MonadIO m => Keymap -> m ()
expireShots h = for_ (h^.shots) $ \ref -> do
  old <- readIORef ref
  when (Shot.timed old) $ do
    now <- clock
    storeShots h ref old (Shot.expire now old)

commitShots :: MonadIO m => Keymap -> m [Keycode]
commitShots h = case h^.shots of
  Nothing -> pure []
  Just ref -> do
    old <- readIORef ref
    now <- if Shot.timed old then clock else pure 0
    let (next,mods) = Shot.commit now old
    storeShots h ref old next
    pure mods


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
  expireShots h
  layers <- readIORef (h^.stack)
  direct <- readIORef (h^.explicit)
  pinned <- readIORef (h^.locks)
  let refresh updated = do
        writeIORef (h^.explicit) (updated^.Ls.stack)
        refreshStack h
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
    ChangeShot event -> for_ (h^.shots) $ \ref -> do
      now <- clock
      old <- readIORef ref
      storeShots h ref old (Shot.update now event old)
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
  expireShots h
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

{-# OPTIONS_GHC -Wno-orphans #-}
module KMonad.App.Types
  ( AppCfg(..)
  , AppEnv(..)
  , KEnv(..)
  , HasAppCfg(..)
  , HasAppEnv(..)
  , HasKEnv(..)
  )
where

import KMonad.Prelude
import GHC.Clock (getMonotonicTimeNSec)

import UnliftIO.Process (CreateProcess(close_fds, std_out, std_in), StdStream(..), createProcess_, shell)

import KMonad.Keyboard
import KMonad.Keyboard.IO
import KMonad.Model.Action
import KMonad.Model.Button
import qualified KMonad.Model.Output as O
import qualified KMonad.Model.Autocorrect as AC
import qualified KMonad.Model.Pointer as P
import qualified KMonad.Model.Override as Override
import KMonad.Model.Combo (Combos)
import qualified KMonad.Model.LeaderSource as Leader
import qualified KMonad.Model.LayerRules as Rules
import qualified RIO.Vector.Boxed as V
import KMonad.Model.BEnv
import KMonad.Util

import qualified KMonad.Model.Dispatch as Dp
import qualified KMonad.Model.Hooks    as Hs
import qualified KMonad.Model.Sluice   as Sl
import qualified KMonad.Model.Keymap   as Km

--------------------------------------------------------------------------------
-- $appcfg
--
-- The 'AppCfg' and 'AppEnv' records store the configuration and runtime
-- environment of KMonad's app-loop respectively. This contains nearly all of
-- the components required to run KMonad.
--
-- Note that the 'AppEnv' is still not sufficient to satisfy 'MonadK', since
-- there are times where we are not processing a button push. I.e. 'MonadK' is a
-- series of operations that allow us to specify how to deal with the current
-- button-push, but it required us to have actually registered a push (or
-- release) of some button. 'AppEnv' exists before any buttons have been pushed,
-- and therefore contains no information about 'the current button push' (nor
-- could it). Later in this module we specify KEnv as a combination of AppEnv
-- and a BEnv. It is that environment that we use to satisfy 'MonadK'.

-- | Record of all the configuration options required to run KMonad's core App
-- loop.
data AppCfg = AppCfg
  { _keySinkDev   :: Acquire KeySink   -- ^ How to open a 'KeySink'
  , _keySourceDev :: Acquire KeySource -- ^ How to open a 'KeySource'
  , _keymapCfg    :: LMap Button       -- ^ The map defining the 'Button' layout
  , _firstLayer   :: LayerTag          -- ^ Active layer when KMonad starts
  , _fallThrough  :: Bool              -- ^ Whether uncaught events should be emitted or not
  , _allowCmd     :: Bool              -- ^ Whether shell-commands are allowed
  , _startDelay   :: Milliseconds      -- ^ How long to wait before acquiring the input keyboard
  , _keyOutDelay  :: Maybe Milliseconds -- ^ How long to wait after each key event outputted
  , _comboCfg :: Maybe (Map (Maybe LayerTag) (Combos Int), [(Keycode, Button)])
  , _trackOutput :: Bool
  , _overrideCfg :: Maybe Override.Overrides
  , _trackFlow :: Bool
  , _trackQuickTap :: Bool
  , _swapEnabled :: Bool
  , _keyLockEnabled :: Bool
  , _leaderEnabled :: Bool
  , _layerRulesCfg :: Rules.Rules
  , _oneShotEnabled :: Bool
  , _autocorrectCfg :: Maybe AC.State
  , _repeatIgnoreCfg :: [Keycode]
  }
makeClassy ''AppCfg


-- | Environment of a running KMonad app-loop
data AppEnv = AppEnv
  { -- Stored copy of cfg
    _keAppCfg   :: AppCfg
  , _comboBindings :: V.Vector BEnv

    -- General IO
  , _keLogFunc  :: LogFunc
  , _statusActive :: Bool
  , _controlActive :: Bool
  , _keySink    :: KeySink
  , _keySource  :: KeySource

    -- Pull chain
  , _dispatch   :: Dp.Dispatch
  , _inHooks    :: Hs.Hooks
  , _sluice     :: Sl.Sluice

    -- Other components
  , _keymap     :: Km.Keymap
  , _outHooks   :: Hs.Hooks
  , _outVar     :: TMVar (Either KeyEvent (Switch,P.Action))
  , _outputState :: Maybe (IORef O.Output)
  , _overrideState :: Maybe (IORef Override.Overrides)
  , _pressTime :: Maybe Word64
  -- The switch cell is unique to the resolved binding, including layers
  -- and virtual combos. Keep only the previous tap, never a per-key log.
  , _tapMemory :: Maybe (IORef (Maybe (MVar Switch, Word64)))
  , _previousTap :: Maybe (MVar Switch, Word64)
  , _mirrors :: Maybe (IORef [(KeyEvent,Map Keycode Keycode)])
  , _lockState :: IORef (Maybe (Maybe KeyEvent))
  , _termOffset :: IORef Int
  , _leaderGate :: Maybe Leader.Gate
  }
makeClassy ''AppEnv

instance HasLogFunc AppEnv where logFuncL = keLogFunc
instance HasAppCfg  AppEnv where appCfg   = keAppCfg

--------------------------------------------------------------------------------
-- $kenv
--

-- | The complete environment capable of satisfying 'MonadK'
data KEnv = KEnv
  { _kAppEnv :: AppEnv -- ^ The app environment containing all the components
  , _kBEnv   :: BEnv   -- ^ The environment describing the currently active button
  }
makeClassy ''KEnv

instance HasAppCfg  KEnv where appCfg       = kAppEnv.appCfg
instance HasAppEnv  KEnv where appEnv       = kAppEnv
instance HasBEnv    KEnv where bEnv         = kBEnv
instance HasLogFunc KEnv where logFuncL     = kAppEnv.logFuncL

-- | Hook up all the components to the different 'MonadK' functionalities
instance MonadK (RIO KEnv) where
  -- Binding is found in the stored 'BEnv'
  setMirror table = do
    owner <- bindingEvent Press
    view mirrors >>= mapM_ (\ref -> modifyIORef' ref $ \stack -> case table of
      Just pairs -> (owner,pairs):stack
      Nothing -> filter ((/= owner) . fst) stack)
  armKeyLock = view lockState >>= \ref -> modifyIORef' ref $ \case
    Nothing -> Just Nothing
    active -> active
  tappingTerm base = do
    delta <- view termOffset >>= readIORef
    pure $ if delta == 0 then base else max 1 (base + fromIntegral delta)
  changeTerm delta = view termOffset >>= \ref -> case delta of
    Nothing -> writeIORef ref 0
    Just d -> modifyIORef' ref (max (-60000) . min 60000 . (+ d))
  myBinding = view (bEnv.binding)
  bindingEvent s = do
    b <- view bEnv
    pure $ maybe (mkKeyEvent s (b^.binding)) (comboEvent s (b^.binding)) (b^.virtualId)
  repeatStroke s kind = do
    owner <- bindingEvent Press
    sendOutput $ case s of
      Press -> O.Begin owner kind
      Release -> O.End owner
  toggleCapsWord = sendOutput . O.CapsWord
  magicSwap a b = view overrideState >>= mapM_ (`modifyIORef'` Override.toggleSwap a b)
  composePair plain upper = view outputState >>= \case
    Nothing -> throwString "Unicode pairs require output tracking"
    Just ref -> do
      before <- readIORef ref
      sendOutput O.BeginCompose
      -- The selected sequence contains its own literal Shift strokes. Do
      -- not reroute them through held overrides or consume one-shot keys.
      local (set overrideState Nothing) (if O.shiftDown before then upper else plain)
      sendOutput (O.EndCompose before)
  autocorrect = sendOutput . O.Correct
  pointerAction sw a = do
    view outputState >>= mapM_ (`modifyIORef'` O.resetCorrections)
    view outVar >>= atomically . flip putTMVar (Right (sw,a))
  dynamicMacro cmd = view outputState >>= \case
    Nothing -> throwString "Dynamic macros require output tracking"
    Just ref -> do
      current <- readIORef ref
      let (next,events,timer) = O.macro cmd current
      writeIORef ref $! next
      mapM_ sendResolved events
      for_ timer $ \(ms,tick) -> do
        start <- liftIO getMonotonicTimeNSec
        let deadline = start + ms * 1000000
            schedule delayMs = tHookF InputHook delayMs (dynamicMacro tick) $ \_ -> do
              -- Input hooks are single-use. Keep the original deadline
              -- across live typing and retire cancelled timers promptly.
              active <- O.awaiting tick <$> readIORef ref
              when active $ do
                now <- liftIO getMonotonicTimeNSec
                if now >= deadline then dynamicMacro tick
                  else schedule (fromIntegral ((deadline - now + 999999) `div` 1000000))
              pure NoCatch
        schedule (fromIntegral ms)
  boundStroke = routeStroke False (bindingEvent Press)
  startLeader plan = view leaderGate >>= \case
    Nothing -> throwString "Leader requires input recognition"
    Just gate -> do
      env <- ask
      liftIO $ Leader.activate gate plan $ \a t ->
        runRIO (env & pressTime ?~ t & previousTap .~ Nothing) (runAction a)
  recentTap window = do
    owner <- view (bEnv.lastSwitch)
    previous <- view previousTap
    now <- view pressTime
    pure $ case (previous,now) of
      (Just (source,start),Just end) -> source == owner && end >= start && end - start < window
      _ -> False
  rememberTap = do
    owner <- view (bEnv.lastSwitch)
    time <- view pressTime
    memory <- view tapMemory
    for_ memory $ \ref -> writeIORef ref ((owner,) <$> time)
  hasModifier = view outputState >>= maybe (pure False) (fmap O.modifierDown . readIORef)
  inTypingFlow window = do
    at <- view pressTime
    ref <- view outputState
    case (at,ref) of
      (Just time,Just state) -> O.recentTyping time window <$> readIORef state
      _ -> pure False

-- Evaluate each original stroke once. A replacement bypasses matching and
-- is the stroke observed by Caps Word and repeat history.
routeStroke :: (HasAppEnv e, HasLogFunc e)
  => Bool -> RIO e KeyEvent -> KeyEvent -> RIO e ()
{-# INLINE routeStroke #-}
routeStroke raw owner e = view overrideState >>= \case
  Nothing -> sendOutput (kind e)
  Just ref -> do
    source <- owner
    current <- readIORef ref
    layer <- if Override.scoped current && isPress e
      then view keymap >>= Km.topLayer
      else pure mempty
    -- Snapshot the effective layer before consuming its one-shot claim.
    mods <- if not raw && isPress e && not (O.modifier (e^.keycode))
      then view keymap >>= Km.commitShots
      else pure []
    let route = if raw then Override.applyRaw else Override.applyWith mods
        (next,events) = route layer source (Override.remap current e) current
    writeIORef ref $! next
    mapM_ (sendOutput . kind) events
  where kind = if raw then O.Raw else O.Stroke

-- Output decisions run on the input loop before handing events to the
-- existing paced writer. A repeat never calls stroke recursively.
sendOutput :: (HasAppEnv e, HasLogFunc e) => O.Intent -> RIO e ()
{-# INLINE sendOutput #-}
sendOutput intent = view outputState >>= \case
  Nothing -> case intent of
    O.Raw e -> sendResolved e
    O.Stroke e -> sendResolved e
    _ -> throwString "This button requires output tracking"
  Just ref -> do
    current <- readIORef ref
    now <- if O.needsTime intent current
      then (`div` 1000000) <$> liftIO getMonotonicTimeNSec
      else pure 0
    let (next,events) = O.resolve now intent current
    at <- view pressTime
    writeIORef ref $! maybe next (\t -> O.recordTyping t intent next) at
    mapM_ sendResolved events

{-# INLINE sendResolved #-}
sendResolved :: (HasAppEnv e, HasLogFunc e) => KeyEvent -> RIO e ()
sendResolved e = do
  logDebug $ "Scheduling emit: " <> display e
  view outVar >>= atomically . flip putTMVar (Left e)

instance (HasAppEnv e, HasAppCfg e, HasLogFunc e) => MonadKIO (RIO e) where
  -- Emitting with the keysink
  {-# INLINE emit #-}
  emit e | O.modifier (e^.keycode) = routeStroke True (pure e) e
         | otherwise = sendOutput (O.Raw e)
  stroke e = routeStroke False (pure (set switch Press e)) e
  -- emit e = view keySink >>= flip emitKey e

  -- Pausing is a simple IO action
  pause = threadDelay . (*1000) . fromIntegral

  -- Holding and rerunning through the sluice and dispatch
  hold b = do
    sl <- view sluice
    di <- view dispatch
    if b then Sl.block sl else Sl.unblock sl >>= Dp.rerun di

  -- Hooking is performed with the hooks component
  register l h = do
    hs <- case l of
      InputHook  -> view inHooks
      OutputHook -> view outHooks
    Hs.register hs h

  registerTap h = view inHooks >>= flip Hs.registerTap h

  replayAfter e action' = do
    d <- view dispatch
    Dp.beforeEvent d e action'

  -- Layer-ops are sent to the 'Keymap'
  layerOp o = view keymap >>= \hl -> Km.layerOp hl o

  -- Injecting by adding to Dispatch's rerun buffer
  inject e = do
    di <- view dispatch
    logDebug $ "Injecting event: " <> display e
    Dp.rerun di [e]

  -- Shell-command through spawnCommand
  shellCmd t = do
    f <- view allowCmd
    if f then do
      logInfo $ "Running command: " <> display t
      panel <- view statusActive
      controlled <- view controlActive
      spawnCommand panel controlled (unpack t)
    else
      logInfo $ "Received but not running: " <> display t
   where
    spawnCommand :: MonadIO m => Bool -> Bool -> String -> m ()
    spawnCommand panel controlled cmd = void $ createProcess_ "spawnCommand"
      (shell cmd){ -- We don't want the child process to inherit things like
                   -- our keyboard grab (this would, for example, make it
                   -- impossible for a command to restart KMonad).
                   close_fds   = True
                 , std_out = if panel then UseHandle stderr else Inherit
                 , std_in = if controlled then NoStream else Inherit
                 }

{-# LANGUAGE CPP #-}
{-# LANGUAGE TupleSections #-}
{-|
Module      : KMonad.App.Main
Description : The entry-point to KMonad
Copyright   : (c) David Janssen, 2021
License     : MIT

Maintainer  : janssen.dhj@gmail.com
Stability   : experimental
Portability : non-portable

-}
module KMonad.App.Main
  ( -- * The entry-point to KMonad
    main
  , runApp
  , runAppWithStatus
  , runRuntime
  )
where

import KMonad.Prelude

import KMonad.Args
import KMonad.App.Types
import qualified KMonad.App.Status as Status
import qualified KMonad.App.Runtime as Runtime
import qualified RIO.ByteString as BS
import System.IO.Error (isEOFError)
import KMonad.Keyboard
import KMonad.Util
import KMonad.Model


import KMonad.Model.EventSrc
import GHC.Clock (getMonotonicTimeNSec)
import qualified KMonad.Model.Output as O
import qualified KMonad.Model.Pointer as P
import KMonad.Model.ComboSource
import qualified KMonad.Model.Combo as Combo
import qualified KMonad.Model.LeaderSource as Leader
import qualified RIO.Map as Map
import qualified RIO.Set as Set
import qualified RIO.Vector.Boxed as V
import qualified KMonad.Model.Dispatch as Dp
import qualified KMonad.Model.Hooks    as Hs
import qualified KMonad.Model.Sluice   as Sl
import qualified KMonad.Model.Keymap   as Km

-- FIXME: This should live somewhere else

#ifdef linux_HOST_OS
import System.Posix.Signals (Handler(Ignore), installHandler, sigCHLD)
#endif

--------------------------------------------------------------------------------
-- $start
--
-- How to start KMonad

-- A new map has fresh binding switches. A repeated physical press from
-- a held key must not activate its replacement before the original release.
-- ComboSource already filters repeats for combos and leader keys.
distinctPresses :: MonadIO m => Km.Keymap -> IORef (Set Keycode) -> EventSrc m -> EventSrc m
distinctPresses km held (EventSrc receive post) = EventSrc receive $ post >=> \case
  Nothing -> pure Nothing
  Just e -> do
    down <- readIORef held
    let code = e^.keycode
    if isPress e && Set.member code down
      then pure Nothing
      else do
        writeIORef held $! (if isPress e then Set.insert else Set.delete) code down
        when (isPress e) (Km.notePress km code)
        pure (Just e)

-- Suppress the first release and the following press before the release
-- hooks run. The final release reaches the original binding, even across
-- layer changes. Replayed input bypasses this filter.
lockEvents :: MonadIO m => IORef (Maybe (Maybe KeyEvent)) -> EventSrc m -> EventSrc m
lockEvents ref (EventSrc receive post) = EventSrc receive $ post >=> \case
  Nothing -> pure Nothing
  Just e -> readIORef ref >>= \case
    Nothing -> pure (Just e)
    Just Nothing | isPress e -> writeIORef ref (Just (Just e)) $> Just e
    Just (Just owner) | owner == e -> writeIORef ref Nothing $> Nothing
                      | owner == (e & switch .~ Press) -> pure Nothing
    _ -> pure (Just e)

-- | The first command in KMonad
--
-- Get the invocation from the command-line, then do something with it.
main :: IO ()
main = getCmd >>= runCmd

-- | Execute the provided 'Cmd'
--
-- 1. Construct the log-func
-- 2. Parse the config-file
-- 3. Maybe start KMonad
runCmd :: Cmd -> IO ()
runCmd c = do
  hSetBuffering stdout LineBuffering
  let panel = c^.statusJson
      control = c^.controlStdin
      emit line = BS.hPut stdout (encodeUtf8 (line <> "\n")) >> hFlush stdout
      receive = (Just . decodeUtf8Lenient <$> BS.hGetLine stdin) `catchIO` \err ->
        if isEOFError err then pure Nothing else throwIO err
  o <- logOptionsHandle (if panel || control then stderr else stdout) False <&> setLogMinLevel (c^.logLvl)
  withLogFunc o $ \f -> runRIO f $ do
    (cfg,reload) <- loadRuntime c
    apps <- either throwString pure (Runtime.applications cfg (c^.appLayers))
    unless (control || Map.null apps) $ throwString "--app-layer requires --control"
    let commands = if control then Just (Runtime.Control receive emit (runRIO f reload) apps) else Nothing
    unless (c^.dryRun) $ do
#ifdef linux_HOST_OS
      liftIO . void $ installHandler sigCHLD Ignore Nothing
#endif
      runRuntime commands (if panel then Just emit else Nothing) (c^.stateFile) cfg

--------------------------------------------------------------------------------
-- $init
--
-- The steps required to turn a configuration into the initial KMonad env

-- | Initialize all the components of the KMonad app-loop
--
-- NOTE: This is written in 'ContT' over our normal RIO monad. This is just to
-- to simplify a bunch of nesting of calls. At no point do we make use of
-- 'callCC' or other 'ContT' functionality.
--
initAppEnv :: HasLogFunc e => Maybe Runtime.Queue -> AppCfg -> ContT r (RIO e) AppEnv
initAppEnv queue cfg = do
  -- Get a reference to the logging function
  lgf <- view logFuncL

  -- Wait a bit for the user to release the 'Return' key with which they started KMonad
  threadDelay $ fromIntegral (cfg^.startDelay) * 1000

  -- Acquire the key source and key sink
  snk <- using $ cfg^.keySinkDev
  src <- using $ cfg^.keySourceDev

  -- Initialize the pull-chain components
  phl <- Km.mkKeymapWithRules (cfg^.layerRulesCfg) (cfg^.oneShotEnabled) (cfg^.firstLayer) (cfg^.keymapCfg)
  gate <- if cfg^.leaderEnabled then Just <$> Leader.newGate else pure Nothing
  (bindings,events,barrier) <- case cfg^.comboCfg of
    Nothing | isJust gate -> do
      (es,waiting) <- comboSource (isJust queue) src phl (Map.singleton Nothing Combo.noCombos) V.empty gate
      pure (V.empty,es,Just waiting)
    Nothing -> do
      let receive = do
            e <- awaitKey src
            if isJust (captureTime e) then pure e else do
              now <- liftIO getMonotonicTimeNSec
              pure (capturedAt (now `div` 1000000) e)
      es <- pullToESrc "receiver_proc" (if cfg^.trackFlow || cfg^.trackQuickTap then receive else awaitKey src)
      filtered <- case queue of
        Nothing -> pure es
        Just _ -> (\held -> distinctPresses phl held es) <$> newIORef Set.empty
      pure (V.empty,filtered,Nothing)
    Just (plans,rules) -> do
      bs <- V.fromList <$> for (zip [0..] rules) (\(i,(k,b)) -> do
        env <- initBEnv b k
        pure (env & virtualId ?~ i))
      (es,waiting) <- comboSource (isJust queue) src phl plans bs gate
      pure (bs,es,Just waiting)
  mirror <- if cfg^.swapEnabled then Just <$> newIORef [] else pure Nothing
  lock <- newIORef Nothing
  let input = if cfg^.keyLockEnabled then lockEvents lock events else events
  dsp <- Dp.mkDispatch (maybe input (`Runtime.multiplex` input) queue)
  hooks <- Hs.mkHooks $ Dp.pull dsp
  ihk <- maybe (pure hooks) (\waiting -> Hs.withCaptureTime dsp waiting hooks) barrier
  slc <- Sl.mkSluice   $ Hs.pull  ihk

  -- Initialize the button environments in the keymap

  -- Initialize output components
  otv <- lift newEmptyTMVarIO
  history <- if cfg^.trackOutput || cfg^.trackFlow
    then Just <$> newIORef (O.withRepeatIgnore (cfg^.repeatIgnoreCfg) $
                            O.withCorrections (cfg^.autocorrectCfg) O.emptyOutput)
    else pure Nothing
  overrides <- traverse newIORef (cfg^.overrideCfg)
  offset <- newIORef 0
  memory <- if cfg^.trackQuickTap then Just <$> newIORef Nothing else pure Nothing
  ohk <- Hs.mkHooks $ EventSrc (takeTMVar otv) (pure . either Just (const Nothing))

  -- One ordered queue preserves modifier + click and drag ordering.
  let writeKey e = do
        emitKey snk e
        for_ (cfg^.keyOutDelay) $ threadDelay . (*1000) . fromIntegral
  case pointerSink snk of
    Nothing -> launch_ "emitter_proc" $
      atomically (takeTMVar otv) >>= either writeKey (const (throwString "No mouse sink"))
    Just send -> do
      state <- newIORef P.initial
      let cleanup = readIORef state >>= mapM_ (liftIO . send) . P.releases
          loopWriter timer = do
            let timeoutStep flag = readTVar flag >>= \ready ->
                  if ready then pure Nothing else retrySTM
            event <- atomically $ maybe retrySTM timeoutStep timer `orElse`
              (Just <$> takeTMVar otv)
            case event of
              Just (Left e) -> writeKey e >> loopWriter timer
              _ -> do
                old <- readIORef state
                let (next,out) = case event of
                      Just (Right (sw,a)) -> P.change sw a old
                      _ -> P.tick old
                mask_ $ do
                  writeIORef state $! next
                  mapM_ (liftIO . send) out
                if not (P.moving next) then loopWriter Nothing
                  else case (event,timer) of
                    (Just _,Just _) -> loopWriter timer
                    _ -> registerDelay 16000 >>= loopWriter . Just
      launch_ "emitter_proc" (loopWriter Nothing `finally` cleanup)
  -- emit e = view keySink >>= flip emitKey e
  pure $ AppEnv
    { _keAppCfg  = cfg
    , _comboBindings = bindings
    , _keLogFunc = lgf
    , _statusActive = False
    , _controlActive = isJust queue
    , _keySink   = snk
    , _keySource = src

    , _dispatch  = dsp
    , _inHooks   = ihk
    , _sluice    = slc

    , _keymap    = phl
    , _outHooks  = ohk
    , _outVar    = otv
    , _outputState = history
    , _overrideState = overrides
    , _pressTime = Nothing
    , _tapMemory = memory
    , _previousTap = Nothing
    , _mirrors = mirror
    , _lockState = lock
    , _termOffset = offset
    , _leaderGate = gate
    }

--------------------------------------------------------------------------------
-- $emit
--
-- How to use a KMonad env to emit keys to the OS
--
-- FIXME: this needs to live somewhere else

-- | Trigger the button-action press currently registered to 'Keycode'
pressKey :: (HasAppEnv e, HasLogFunc e, HasAppCfg e) => Keycode -> RIO e ()
pressKey c = view mirrors >>= \case
  Nothing -> normal
  Just ref -> readIORef ref >>= \case
    (_,pairs):_ | Just target <- Map.lookup c pairs ->
      view keymap >>= flip Km.lookupKey target >>= \case
        Nothing -> pressFallthrough c target
        -- Release follows the physical owner even if the mirror is lifted first.
        Just b -> pressMapped (b & binding .~ c)
    _ -> normal
  where
    normal = view keymap >>= flip Km.lookupKey c >>= \case
      Nothing -> pressFallthrough c c
      Just b -> pressMapped b

pressFallthrough :: (HasAppEnv e, HasLogFunc e, HasAppCfg e) => Keycode -> Keycode -> RIO e ()
pressFallthrough c target = do
  ft <- view fallThrough
  when ft $ do
    stroke $ mkPress target
    await (isReleaseOf c) $ \_ -> stroke (mkRelease target) $> Catch

-- Keep the original binding for release even if the active layer changes.
pressMapped :: HasAppEnv e => BEnv -> RIO e ()
pressMapped b = runBEnv b Press >>= \case
  Nothing -> pure ()
  Just a -> do
    app <- view appEnv
    runRIO (KEnv app b) $ do
      runAction a
      awaitMy Release $ do
        runBEnv b Release >>= traverse_ runAction
        pure Catch

--------------------------------------------------------------------------------
-- $loop
--
-- The app-loop of KMonad

-- | Perform 1 step of KMonad's app loop
--
-- We forever:
-- 1. Pull from the pull-chain until an unhandled event reaches us.
-- 2. If that event is a 'Press' we use our keymap to trigger an action.
loop :: RIO AppEnv ()
loop = do
  source <- Sl.pull <$> view sluice
  flow <- view trackFlow
  memory <- view tapMemory
  forever $ do
    e <- pullESrc source
    if (flow || isJust memory) && isPress e
      then do
        previous <- case memory of
          Nothing -> pure Nothing
          Just ref -> atomicModifyIORef' ref (Nothing,)
        local (set previousTap previous . set pressTime (captureTime e)) (dispatchKey e)
      else dispatchKey e
  where
  dispatchKey :: KeyEvent -> RIO AppEnv ()
  dispatchKey e =
    case e^.switch of
      Press | Just i <- comboId e -> do
        bs <- view comboBindings
        maybe (throwString "Unknown combo") pressMapped (bs V.!? i)
      Press -> pressKey $ e^.keycode
      Release | isJust (comboId e) -> logWarn "Unhandled combo release"
      Release -> view keymap >>= flip Km.lookupKey (e^.keycode) >>= \case
        Nothing -> pure () -- happens frequently with `fallthrough false`
        -- A layer change may have changed the binding since the press.
        Just _ -> logWarn "Unhandled release of mapped key"

-- | All background workers are scoped to the lifetime of the devices.
runRuntime :: HasLogFunc e => Maybe Runtime.Control -> Maybe (Text -> IO ()) -> Maybe FilePath -> AppCfg -> RIO e ()
runRuntime control panel path c = do
  commands <- for control $ \controller -> (controller,) <$> newEmptyTMVarIO
  runContT (initAppEnv (snd <$> commands) c) $ \env ->
    runRIO (env & statusActive .~ (isJust panel || isJust control)) $
      maybe id Runtime.withSettings path $
      maybe id (\emit -> withAsync (Status.watch emit) . const) panel $
      maybe id (\(ctl,q) -> withAsync (Runtime.serve ctl q) . const) commands loop

-- | Send changes to a panel while the keyboard runs.
runAppWithStatus :: HasLogFunc e => (Text -> IO ()) -> AppCfg -> RIO e ()
runAppWithStatus emit = runRuntime Nothing (Just emit) Nothing

-- | Run the event loop with the supplied devices, without changing signal handlers.
runApp :: HasLogFunc e => AppCfg -> RIO e ()
runApp = runRuntime Nothing Nothing Nothing

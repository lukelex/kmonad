{-# LANGUAGE CPP, GeneralizedNewtypeDeriving, NoImplicitPrelude, OverloadedStrings #-}
-- Run each workload separately, e.g. cabal bench events --benchmark-options='hooks +RTS -s'
module Main where

import KMonad.Keyboard hiding (stamp)
import qualified KMonad.Model.Autocorrect as AC
import qualified KMonad.Model.Combo as Combo
import qualified KMonad.Gesture as G
import Data.Time.Clock.System (SystemTime(..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable (peek, poke)
import KMonad.Util (tDiff, using)
import qualified KMonad.Keyboard.IO.Mac.Types as Mac
import qualified KMonad.Keyboard.IO.Windows.Types as Win
import qualified KMonad.Keyboard.IO.Linux.Types as Linux
import KMonad.Keyboard.ComposeSeq (ssComposed)
import KMonad.Args.Parser (parseTokens)
import KMonad.Args.Joiner (joinConfigIO)
import qualified KMonad.Args.Types as A
import KMonad.Model.Action (LayerOp(..), Hook(..), Timeout(..), Catch(..))
import qualified KMonad.Model.Action as Action
import KMonad.Model.Button (emitB, tapAction)
import KMonad.Model.BEnv (initBEnv, runBEnv)
import KMonad.Model.EventSrc
import qualified KMonad.Model.Dispatch as D
import qualified KMonad.Model.Sluice as S
import qualified KMonad.Model.Hooks as H
import qualified KMonad.Model.Keymap as K
import KMonad.Prelude
import KMonad.Util.LayerStack (mkLayerStack)
import qualified KMonad.Util.LayerStack as L
import qualified RIO.HashMap as M
import qualified KMonad.Util.MultiMap as Q
import System.Environment (getArgs)
import qualified RIO.Text as T
#ifdef linux_HOST_OS
import KMonad.Keyboard.IO.Linux.DeviceSource (decode64)
import KMonad.Keyboard.IO.Linux.Types (fromLinuxKeyEvent)
import qualified RIO.ByteString as B
#endif

-- Exercise the joined tap actions, including lazy macro lists, without
-- sleeping or acquiring a device. Only emit and pause are expected here.
newtype Probe a = Probe (RIO (IORef Int) a) deriving (Functor, Applicative, Monad)

countStep :: Probe ()
countStep = Probe $ ask >>= \counter -> modifyIORef' counter (+1)

instance Action.MonadKIO Probe where
  emit e = e `seq` countStep
  pause d = d `seq` countStep
  hold _ = error "unexpected hold"
  register _ _ = error "unexpected hook"
  layerOp _ = error "unexpected layer operation"
  inject _ = error "unexpected injection"
  shellCmd _ = error "unexpected command"

instance Action.MonadK Probe where
  myBinding = pure KeyA
  startLeader _ = error "unexpected leader"
  repeatStroke _ _ = error "unexpected repeat"
  toggleCapsWord _ = error "unexpected caps word"
  magicSwap _ _ = error "unexpected modifier swap"
  composePair _ _ = error "unexpected Unicode pair"
  dynamicMacro _ = error "unexpected macro command"
  autocorrect _ = error "unexpected autocorrect"
  pointerAction _ _ = error "unexpected pointer action"

main :: IO ()
main = do
  args <- getArgs
  runRIO (mempty :: LogFunc) $ flip runContT pure $ do
    let run name action = when (null args || name `elem` args) $
          lift $ replicateM_ 500000 action
    let dictionary = take 10000 [("x" <> pack [a,b,c],"word") |
                       a <- ['a'..'z'], b <- ['a'..'z'], c <- ['a'..'z']]
        compileDict = either (error . unpack) id . AC.compile [KeySpace]
    when (null args || "dictionary" `elem` args) $ lift $ do
      pairs <- newIORef dictionary
      replicateM_ 10 $ readIORef pairs >>= evaluate . compileDict
    ac <- newIORef (compileDict [("teh","the")])
    let correct name word expected undo = run name $ do
          initial <- readIORef ac
          let typed = foldl' (\s k -> fst (AC.press k False True s)) initial word
              (next,out) = AC.press KeySpace False True typed
          unless (out == expected && snd (AC.command AC.Undo True next) == undo) $
            throwString "incorrect edit or undo"
        taps = concatMap (\k -> [mkPress k,mkRelease k])
    correct "edit" [KeyT,KeyE,KeyH] (taps [KeyBackspace,KeyBackspace,KeyH,KeyE])
      (taps [KeyBackspace,KeyBackspace,KeyBackspace,KeyE,KeyH,KeySpace])
    correct "miss" [KeyT,KeyH,KeyE] [] []
    combos <- newIORef $ either (error . unpack) id $ Combo.compile 30
      [([KeyJ,KeyK],KeyEsc),([KeyJ,KeyK,KeyL],KeyTab)]
    let chord name keys expected = run name $ do
          initial <- readIORef combos
          let go _ [] = []
              go s ((t,e):es) = let (next,out) = Combo.advance t (Just e) s in out <> go next es
          unless (go initial (zip [1..] keys) == expected) $ throwString "incorrect combo"
    chord "chord" (map mkPress [KeyJ,KeyK,KeyL] <> map mkRelease [KeyK,KeyL,KeyJ])
      [Combo.Chord 3 Press KeyTab, Combo.Chord 4 Release KeyTab]
    chord "prefix" [mkPress KeyJ,mkRelease KeyJ]
      [Combo.Physical 1 (mkPress KeyJ),Combo.Physical 2 (mkRelease KeyJ)]
    -- Keep tokenization and device acquisition out of the join benchmarks.
    let codes = take 48 [Key1 ..]
        rows = map tshow [1 .. 100 :: Int]
        check km = unless (M.size (km^.L.items) == length rows * length codes) $
          throwString "missing layer bindings"
        config = A.KDefCfg [A.SIToken inputToken, A.SOToken outputToken, A.SCmpSeqDelay 5]
#ifdef linux_HOST_OS
        inputToken = A.KDeviceSource "unused" False
        outputToken = A.KUinputSink "unused" Nothing
#elif defined(mingw32_HOST_OS)
        inputToken = A.KLowLevelHookSource
        outputToken = A.KSendEventSink Nothing
#else
        inputToken = A.KIOKitSource Nothing
        outputToken = A.KKextSink
#endif
        source = A.KDefSrc (A.DefSrc Nothing (map A.KEmit codes))
        joinWork name steps button = when (null args || name `elem` args) $ lift $ do
          let row = map (A.LButton . button) codes
          tokens <- newIORef (config : source : [A.KDefLayer (A.DefLayer n row) | n <- rows])
          replicateM_ 20 $ do
            cfg <- readIORef tokens >>= joinConfigIO
            -- Force feature detection even when no device is acquired.
            when (or [A._needsHistory cfg,A._needsFlow cfg,A._needsQuickTap cfg,A._needsSwap cfg,
                      A._needsKeyLock cfg,A._needsLeader cfg,A._needsOneShot cfg]) $
              throwString "unexpected feature in join workload"
            let km = A._km cfg
            check km
            counter <- newIORef 0
            let Probe exercise = forM_ (km^.L.items) $ \b -> Action.runAction (b^.tapAction)
            runRIO counter exercise
            total <- readIORef counter
            unless (total == steps * M.size (km^.L.items)) $ throwString "incorrect macro length"
    joinWork "join-plain" 2 A.KEmit
    joinWork "join-compose" 8 (\c -> A.KComposeSeq [A.KEmit KeyO, A.KEmit c])
    joinWork "join-macro" 23 (\c -> A.KTapMacro (replicate 8 (A.KEmit c)) (Just 5))
    when (null args || "layers" `elem` args) $ lift $ do
      raw <- newIORef [(n, zip codes codes) | n <- rows]
      replicateM_ 100 $ readIORef raw >>= check . mkLayerStack
    -- Read mutable inputs to avoid sharing one evaluated result across runs.
    stamp <- newIORef (MkSystemTime 1700000001 1234567)
    run "elapsed" $ do
      end <- readIORef stamp
      evaluate (tDiff (MkSystemTime 1700000000 987654321) end)
    key <- newIORef (mkPress KeyA)
    run "display" $ readIORef key >>= evaluate . T.length . textDisplay
    -- Exercise both translation directions without requiring native drivers.
    keys <- newIORef [mkPress KeyA, mkRelease KeySpace, mkPress KeyLeftShift, mkRelease KeyF1,
                      mkPress KeyNextSong, mkRelease KeyPlayPause]
    run "linux-output" $ do
      now <- readIORef stamp
      events <- readIORef keys
      forM_ events $ \e -> do
        let Linux.LinuxKeyEvent (s,n,t,c,v) = Linux.toLinuxKeyEvent e now
            Linux.LinuxKeyEvent (ss,sn,st,sc,sv) = Linux.sync now
        unless (s == ss && n == sn && t == 1 && c == fromIntegral (fromEnum (e^.keycode))
                && v == (if isPress e then 1 else 0) && st == 0 && sc == 0 && sv == 0) $
          throwString "Linux output conversion failed"
    when (null args || "windows" `elem` args) $ liftIO $ alloca $ \ptr ->
      replicateM_ 500000 $ readIORef keys >>= mapM_ (\e -> do
        either throwIO (poke ptr) (Win.toWinKeyEvent e)
        raw <- peek ptr
        case Win.fromWinKeyEvent raw of
          Right actual | actual == e -> pure ()
          _ -> throwString "Windows key conversion failed")
    when (null args || "mac" `elem` args) $ liftIO $ alloca $ \ptr ->
      replicateM_ 500000 $ readIORef keys >>= mapM_ (\e -> do
        either throwIO (poke ptr) (Mac.toMacKeyEvent e)
        raw <- peek ptr
        case Mac.fromMacKeyEvent raw of
          Just (Right actual) | actual == e -> pure ()
          _ -> throwString "Mac key conversion failed")
    when (null args || "device" `elem` args) $ do
      src <- using =<< lift (mkKeySource (pure ()) pure (const (readIORef key)))
      snk <- using =<< lift (mkKeySink (pure ()) pure (const (writeIORef key)))
      lift $ replicateM_ 500000 (awaitKey src >>= emitKey snk)
    -- Measure the one-time cost of constructing the name table.
    when (null args || "names" `elem` args) $ lift $
      void $ evaluate (length (keyNames ^.. Q.itemed))
    when (null args || "gesture" `elem` args) $ lift $ do
      input <- newIORef (T.unwords (replicate 16 "C-S-a b c"))
      replicateM_ 5000 $ do
        text <- readIORef input
        case G.prsGesture text of
          Left err -> throwString (show err)
          Right g -> void $ evaluate (length (G._gesture g))
    when (null args || "around" `elem` args) $ lift $ do
      input <- newIORef (foldMap G.tap [1..64 :: Int])
      replicateM_ 20000 $ do
        g <- readIORef input
        void $ evaluate (G.around 0 g)
    let ready = EventSrc (pure ()) (const (pure (Just (mkPress KeyA))))
    dispatch <- D.mkDispatch ready
    sluice <- S.mkSluice (D.pull dispatch)
    run "hold" $ do
      S.block sluice
      S.unblock sluice >>= D.rerun dispatch
    run "buffer" $ do
      S.block sluice
      case S.pull sluice :: EventSrc (RIO LogFunc) of
        EventSrc attempt complete -> do
          result <- atomically attempt >>= complete
          when (isJust result) $ throwString "blocked event escaped"
      batch <- S.unblock sluice
      unless (batch == [mkPress KeyA]) $ throwString "lost buffered event"
    let takeExpected expected = do
          actual <- pullESrc (D.pull dispatch)
          unless (actual == expected) $ throwString "incorrect dispatch order"
    run "dispatch" (takeExpected (mkPress KeyA))
    run "inject" $ do
      D.rerun dispatch [mkRelease KeyB]
      takeExpected (mkRelease KeyB)
    when (null args || "replay" `elem` args) $ lift $ do
      let batch = concatMap (\k -> [mkPress k, mkRelease k]) (take 16 [KeyA ..])
      replicateM_ 16000 $ do
        D.rerun dispatch batch
        mapM_ takeExpected batch
    hooks <- H.mkHooks ready
    when (null args || "renew" `elem` args) $ lift $ do
      calls <- newIORef (0 :: Int)
      let renew = H.register hooks $ Hook Nothing $ \_ -> do
            modifyIORef' calls (+1)
            n <- readIORef calls
            when (n < 500000) renew
            pure NoCatch
      renew
      replicateM_ 500000 (pullESrc (H.pull hooks))
      n <- readIORef calls
      unless (n == 500000) $ throwString "lost a renewed hook"
    run "hooks" (pullESrc (H.pull hooks))
    run "active" $ do
      replicateM_ 4 $ H.register hooks (Hook Nothing (const (pure NoCatch)))
      void $ pullESrc (H.pull hooks)
    when (null args || "literal" `elem` args) $ lift $ do
      let literal = T.replicate 128 "The quick brown fox jumps over the lazy dog! "
      src <- newIORef ("(defalias t (text \"" <> literal <> "\"))")
      replicateM_ 500 $ do
        t <- readIORef src
        case parseTokens t of
          Right [A.KDefAlias [(_,A.KText bs _)]] | length bs == T.length literal -> pure ()
          _ -> throwString "incorrect literal parse"
    let parseRow name row = when (null args || name `elem` args) $ lift $ do
          input <- newIORef ("(deflayer base " <> T.unwords (replicate 64 row) <> ")")
          replicateM_ 500 $ do
            text <- readIORef input
            case parseTokens text of
              Right [A.KDefLayer (A.DefLayer _ buttons)] | length buttons == 384 -> pure ()
              _ -> throwString "incorrect layer parse"
    parseRow "plain" "a b c d esc 1"
    parseRow "sparse" "_ XX _ _ _ XX"
    parseRow "refs" "@left @right @tap @shift @mod @nav"
    parseRow "mods" "C-a S-b M-c RS-d C-S-e A-f"
    parseRow "shifted" "A B C D E F"
    when (null args || "compose" `elem` args) $ lift $ do
      let chars = T.unwords [T.singleton c | (_,c,_) <- ssComposed]
      forM_ [1..100 :: Int] $ \i ->
        case parseTokens ("(deflayer test" <> tshow i <> " " <> chars <> " )") of
          Left err -> throwString (show err)
          Right tokens -> void $ evaluate (length tokens)
    km <- K.mkKeymap "base" $ mkLayerStack
      [("base", [(KeyA, emitB KeyB)]), ("overlay", [(KeyB, emitB KeyA)])]
    lift $ K.layerOp km (PushLayer "overlay")
    run "toggle" $ do
      K.layerOp km (PopLayer "overlay")
      K.layerOp km (PushLayer "overlay")
    let overlays = take 6 rows
    stacked <- K.mkKeymap "base" $ mkLayerStack
      (("base", [(KeyA, emitB KeyB)]) : [(n, []) | n <- overlays])
    lift $ mapM_ (K.layerOp stacked . PushLayer) overlays
    run "promote" $ mapM_ (K.layerOp stacked . PushLayer) overlays
    run "middle" $ do
      K.layerOp stacked (PopLayer "3")
      K.layerOp stacked (PushLayer "3")
      K.layerOp stacked (PushLayer "6")
    run "lookup" $ forM_ [KeyA, KeyB, KeyC] $ \k -> K.lookupKey km k >>= evaluate
    button <- initBEnv (emitB KeyB) KeyA
    run "switch" $ forM_ [Press, Press, Release] $ \s -> runBEnv button s >>= evaluate
#ifdef linux_HOST_OS
    -- Read through a mutable reference to prevent sharing a single decode.
    input <- newIORef (B.replicate 16 0 <> B.pack [1,0,30,0,1,0,0,0])
    run "decode" $ do
      bytes <- readIORef input
      case decode64 bytes of
        Right e -> evaluate (fromLinuxKeyEvent e)
        Left err -> error err
#endif
    when (null args || "timers" `elem` args) $ lift $
      replicateM_ 10000 $ do
        H.register hooks (Hook (Just (Timeout 60000 (pure ()))) (const (pure NoCatch)))
        void $ pullESrc (H.pull hooks)

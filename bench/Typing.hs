{-# LANGUAGE NoImplicitPrelude, OverloadedStrings, LambdaCase #-}
-- cabal bench typing --benchmark-options='200000 +RTS -N2 -s'
-- cabal bench typing --benchmark-options='profile 200000 500 warn +RTS -N2 -s'
-- cabal bench typing --benchmark-options='soak 1000000 500 warn +RTS -N2 -s'
-- Set KMONAD_BENCH_STATUS=1 to include panel sampling and JSON encoding.
-- Set KMONAD_BENCH_CONTROL=1 to include the idle command channel.
module Main where

import GHC.Clock (getMonotonicTimeNSec)
import KMonad.App.Main (runRuntime)
import KMonad.App.Runtime (Control(..))
import KMonad.App.Types
import KMonad.Args.Joiner (joinConfigIO)
import KMonad.Args.Parser (parseTokens)
import KMonad.Args.Types (CfgToken(..))
import KMonad.Keyboard.IO.Linux.DeviceSource (decode64)
import KMonad.Keyboard.IO.Linux.Types
import KMonad.Prelude
import qualified KMonad.Model.Pointer as P
import Profile
import qualified RIO.ByteString as B
import System.Environment (getArgs, lookupEnv)
import System.IO (print, putStrLn)

-- Parse and join a normal keyboard configuration, but never acquire its devices.
config :: Text
config = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a b c d e g h i)"
  , "(deflayer base x y (layer-toggle nav) (tap-macro j k) (around lsft l)"
  , " (tap-next-press esc lctl) (tap-hold 500 esc lalt) (tap-hold 2 esc rctl))"
  , "(deflayer nav left _ _ _ _ _ _ _)"
  ]

tap :: Keycode -> [KeyEvent]
tap k = [mkPress k, mkRelease k]

-- Ten keystrokes, including a layer change while a key remains down,
-- a macro, a modifier, fallthrough, and an injected press.
typed, expected :: [KeyEvent]
typed = concat
  [ [mkPress KeyA, mkPress KeyB, mkRelease KeyA, mkRelease KeyB]
  , [mkPress KeyC, mkPress KeyA, mkRelease KeyC, mkRelease KeyA]
  , tap KeyD, tap KeyE, tap KeyF
  , [mkPress KeyG], tap KeyA, [mkRelease KeyG], tap KeyG
  ]
expected = concat
  [ [mkPress KeyX, mkPress KeyY, mkRelease KeyX, mkRelease KeyY]
  , tap KeyLeft, tap KeyJ, tap KeyK
  , [mkPress KeyLeftShift], tap KeyL, [mkRelease KeyLeftShift], tap KeyF
  , [mkPress KeyLeftCtrl], tap KeyX, [mkRelease KeyLeftCtrl], tap KeyEsc
  ]

-- All input codes in this fixture fit in a byte.
record :: KeyEvent -> ByteString
record e = B.replicate 16 0 <> B.pack [1,0,fromIntegral (fromEnum (e^.keycode)),0,v,0,0,0]
  where v = if e^.switch == Press then 1 else 0

-- During a soak, interleave timed decisions with the normal workload.
-- H buffers the macro and I until H is tapped. The macro's K remains
-- pressed across I's hold timeout and is released only when D goes up.
overlap, overlapOutput :: [KeyEvent]
overlap = [mkPress KeyH, mkPress KeyD, mkPress KeyI,
           mkRelease KeyH, mkRelease KeyI, mkRelease KeyD]
overlapOutput = tap KeyEsc <> tap KeyJ <> [mkPress KeyK] <>
                tap KeyRightCtrl <> [mkRelease KeyK]

simpleConfig :: Text
simpleConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a b c d e g j k l m n o p q r s)"
  , "(deflayer base x y c d e g j k l m n o p q r s)"
  ]

comboRules :: Text
comboRules = unlines
  [ "(defcombo 500 (j k) esc (j k l) tab"
  , " (j k m) a (j k n) b (j k o) c (j k p) d"
  , " (j k q) e (j k r) f (j k s) g (m n) space)"
  ]

-- Longest match, shorter match on release, failed prefix, disjoint chord.
chords, chordOutput :: [KeyEvent]
chords = concatMap (\ks -> map mkPress ks <> map mkRelease ks)
  [[KeyJ,KeyK,KeyL],[KeyK,KeyJ],[KeyJ],[KeyN,KeyM]]
chordOutput = concatMap tap [KeyTab,KeyEsc,KeyJ,KeySpace]

repeatConfig :: Text
repeatConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a b c d e)"
  , "(deflayer base C-z (alternate-repeat) (repeat-key) left (alternate-repeat (left up)))"
  ]

repeatInput, repeatOutput :: [KeyEvent]
repeatInput = concatMap tap [KeyA,KeyB,KeyC,KeyD,KeyE,KeyC]
repeatOutput = concatMap shortcut [KeyZ,KeyY,KeyZ] <> concatMap tap [KeyLeft,KeyUp,KeyLeft]
  where shortcut k = [mkPress KeyLeftCtrl] <> tap k <> [mkRelease KeyLeftCtrl]

capsConfig :: Text
capsConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a b c d e f g)"
  , "(deflayer base (caps-word) y x - 2 spc q)"
  ]

-- Overlap two letters, then roll from a shifted minus into a digit.
-- The space ends the word so Q must arrive without Shift.
capsInput, capsOutput :: [KeyEvent]
capsInput = tap KeyA <>
  [mkPress KeyB,mkPress KeyC,mkRelease KeyB,mkRelease KeyC,
   mkPress KeyD,mkPress KeyE,mkRelease KeyD,mkRelease KeyE] <> tap KeyF <> tap KeyG
capsOutput =
  [mkPress KeyLeftShift,mkPress KeyY,mkPress KeyX,mkRelease KeyY,mkRelease KeyX,mkRelease KeyLeftShift,
   mkPress KeyLeftShift,mkPress KeyMinus,mkRelease KeyLeftShift,mkPress Key2,mkRelease KeyMinus,mkRelease Key2]
   <> tap KeySpace <> tap KeyQ

overrideConfig :: Text
overrideConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a b c d)"
  , "(deflayer base lsft x bspc q)"
  , "(defoverride (shift x) (lctl y) (shift bspc) del)"
  ]

-- Release Shift first, then roll through an unrelated key while Delete
-- is held. Verify the restored Shift goes back up before the next round.
overrideInput, overrideOutput :: [KeyEvent]
overrideInput =
  [mkPress KeyA,mkPress KeyB,mkRelease KeyA,mkRelease KeyB,
   mkPress KeyA,mkPress KeyC] <> tap KeyD <> [mkRelease KeyC,mkRelease KeyA]
overrideOutput =
  tap KeyLeftShift <> [mkPress KeyLeftCtrl] <> tap KeyY <> [mkRelease KeyLeftCtrl] <>
  tap KeyLeftShift <> [mkPress KeyDelete,mkPress KeyLeftShift] <> tap KeyQ <>
  [mkRelease KeyLeftShift,mkRelease KeyDelete] <> tap KeyLeftShift

chordalConfig :: Text
chordalConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a b d j k)"
  , "(defhands (left a b d) (right j k))"
  , "(deflayer base (chordal-hold 200 x lctl) y d (chordal-hold 200 j rsft) k)"
  ]

-- Roll A into B and J into K, then use each as an opposite-hand modifier.
chordalInput, chordalOutput :: [KeyEvent]
chordalInput = roll KeyA KeyB <> roll KeyJ KeyK <> chord KeyA KeyK <> chord KeyJ KeyD
  where roll a b = [mkPress a,mkPress b,mkRelease a,mkRelease b]
chordalOutput = concatMap tap [KeyX,KeyY,KeyJ,KeyK] <>
  chord KeyLeftCtrl KeyK <> chord KeyRightShift KeyD

chord :: Keycode -> Keycode -> [KeyEvent]
chord a b = [mkPress a] <> tap b <> [mkRelease a]

flowConfig :: Text
flowConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a b d j)"
  , "(defalias dual (tap-hold-next-press 200 y lctl))"
  , "(deflayer base x (flow-tap 150 @dual) (flow-tap 150 (tap-hold-next-press 200 d lctl)) j)"
  ]

flowInput, flowOutput :: [KeyEvent]
flowInput = tap KeyA <> chord KeyB KeyJ <> tap KeyEsc <> chord KeyD KeyJ
flowOutput = concatMap tap [KeyX,KeyY,KeyJ,KeyEsc] <> chord KeyLeftCtrl KeyJ

autoConfig :: Text
autoConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a b i j)"
  , "(deflayer base (auto-shift 175 x) (auto-shift 175 y) (auto-shift 1 1) lctl)"
  ]

autoInput, autoOutput :: [KeyEvent]
autoInput = tap KeyB <> chord KeyA KeyK <> chord KeyJ KeyA
autoOutput = concatMap tap [KeyY,KeyX,KeyK] <> chord KeyLeftCtrl KeyX

quickConfig :: Text
quickConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a b)"
  , "(deflayer base (quick-tap 150 200 bspc lctl) y)"
  ]

quickInput, quickOutput :: [KeyEvent]
quickInput = tap KeyA <> chord KeyA KeyB <> chord KeyA KeyJ
quickOutput = tap KeyBackspace <> chord KeyBackspace KeyY <> chord KeyLeftCtrl KeyJ

retroConfig :: Text
retroConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a b i)"
  , "(deflayer base (retro-tap 200 x lctl) y (retro-tap 1 d rctl))"
  ]

retroInput, retroOutput :: [KeyEvent]
retroInput = tap KeyA <> chord KeyA KeyB
retroOutput = tap KeyX <> chord KeyLeftCtrl KeyY

leaderConfig :: Text
leaderConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a b j k)"
  , "(deflayer base (leader 500 (j) home (j b) y (k k) esc) b x k)"
  , "(defcombo 500 (j k) tab)"
  ]

leaderInput, leaderOutput :: [KeyEvent]
leaderInput = tap KeyA <> chord KeyJ KeyB <> tap KeyA <> chord KeyJ KeyK <> chord KeyJ KeyK
leaderOutput = tap KeyY <> chord KeyX KeyK <> tap KeyTab

triConfig :: Text
triConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a s b j)"
  , "(deftri low high adjust)"
  , "(deflayer base (layer-toggle low) (layer-toggle high) b j)"
  , "(deflayer low _ _ _ left)"
  , "(deflayer high _ _ _ right)"
  , "(deflayer adjust _ _ y home)"
  ]

triInput, triOutput :: [KeyEvent]
triInput = [mkPress KeyA,mkPress KeyS] <> tap KeyB <> [mkPress KeyJ,mkRelease KeyA,mkRelease KeyJ]
        <> tap KeyJ <> [mkRelease KeyS] <> tap KeyJ
triOutput = concatMap tap [KeyY,KeyHome,KeyRight,KeyJ]

lockConfig :: Text
lockConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a s d b j)"
  , "(deflayer base (layer-toggle nav) (layer-lock) (layer-lock nav) b j)"
  , "(deflayer nav _ _ _ y left)"
  ]

lockInput, lockOutput :: [KeyEvent]
lockInput = chord KeyA KeyS <> tap KeyB <> tap KeyD <> tap KeyJ <> tap KeyD
         <> [mkPress KeyA] <> tap KeyS <> tap KeyJ <> [mkRelease KeyA] <> tap KeyJ
lockOutput = concatMap tap [KeyY,KeyJ,KeyLeft,KeyJ]

shotConfig :: Text
shotConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a s d b j k)"
  , "(deflayer base (one-shot-mod lsft) (one-shot-layer nav) (one-shot-cancel) b j k)"
  , "(deflayer nav _ _ _ y left right)"
  ]

shotInput, shotOutput :: [KeyEvent]
shotInput = concatMap tap [KeyA,KeyS,KeyB,KeyJ,KeyA,KeyA,KeyK,KeyD] <>
  [mkPress KeyS] <> tap KeyJ <> tap KeyK <> [mkRelease KeyS] <> tap KeyJ
shotOutput = chord KeyLeftShift KeyY <> tap KeyJ <> chord KeyLeftShift KeyK <>
  concatMap tap [KeyLeft,KeyRight,KeyJ]

dynamicConfig :: Text
dynamicConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a s b j k h d)"
  , "(deflayer base (macro-record 1) (macro-stop) y j k lsft (macro-play 1))"
  ]

dynamicInput, dynamicOutput :: [KeyEvent]
dynamicInput = tap KeyA <> chord KeyH KeyJ <> concatMap tap [KeyK,KeyS,KeyD,KeyB]
dynamicOutput = concat (replicate 2 (chord KeyLeftShift KeyJ <> tap KeyK)) <> tap KeyY

mouseConfig :: Text
mouseConfig = unlines
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc a s d b)"
  , "(deflayer base (mouse-button left) (mouse-move right) (mouse-scroll down) y)"
  ]

correctionConfig :: Text
correctionConfig = unlines $
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\")"
  , " fallthrough true key-seq-delay 0)"
  , "(defsrc t e h spc b)"
  , "(deflayer base t e h spc y)"
  , "(defautocorrect \"teh\" \"the\""
  ] <> take 9999 ["\"x" <> pack [a,b,c] <> "\" \"word\"" |
                    a <- ['a'..'z'], b <- ['a'..'z'], c <- ['a'..'z']] <> [")"]

correctionInput, correctionOutput :: [KeyEvent]
correctionInput = concatMap tap [KeyT,KeyE,KeyH,KeySpace,KeyB,KeySpace]
correctionOutput = concatMap tap [KeyT,KeyE,KeyH,KeyBackspace,KeyBackspace,KeyH,KeyE,KeySpace,KeyY,KeySpace]

-- Each workload ends in the same B -> Y probe, with all state restored.
data Gesture = Ordered | Dance | Adjust | KeyLock | TapToggle | Mirror deriving (Eq,Show,Read,Enum,Bounded)

gesture :: Gesture -> (Text,[KeyEvent],[KeyEvent])
gesture kind = (header <> bindings, input <> tap KeyB, output <> tap KeyY)
  where
    header = "(defcfg input (device-file \"unused\") output (uinput-sink \"unused\") fallthrough true key-seq-delay 0) (defsrc a b j k) "
    (bindings,input,output) = case kind of
      Ordered -> ("(deflayer base a y j k) (defcombo 500 (j k) esc :ordered true :must-tap 500)",
                  chord KeyJ KeyK, tap KeyEsc)
      Dance -> ("(deflayer base (tap-dance 500 :tap x :hold lctl :double-tap esc :double-hold lsft) y j k)",
                tap KeyA <> tap KeyA <> chord KeyA KeyJ, tap KeyEsc <> chord KeyLeftCtrl KeyJ)
      Adjust -> ("(deflayer base (tapping-term-inc 5) y (tap-hold 500 x lctl) (tapping-term-reset))",
                 tap KeyA <> tap KeyJ <> tap KeyK, tap KeyX)
      KeyLock -> ("(deflayer base (key-lock) y lctl k)",
                  tap KeyA <> tap KeyJ <> tap KeyK <> tap KeyJ, chord KeyLeftCtrl KeyK)
      TapToggle -> ("(deflayer base (layer-tap-toggle nav 2 :timeout 500) y j k) (deflayer nav _ _ x _)",
                    tap KeyA <> tap KeyA <> tap KeyJ <> tap KeyA <> tap KeyA, tap KeyX)
      Mirror -> ("(deflayer base (swap-hands (j k)) y j k)", chord KeyA KeyJ, tap KeyK)

data Mode = GestureMode Gesture | Plain | Profile | Soak | Simple | Unrelated | Overlap | Repeats | Caps | Overrides | Chordal | Flow | Auto | Quick | Retro | Leader | Tri | Lock | Shots | Dynamic | Mouse | Correction deriving Eq

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["gestures",n] -> forM_ [Ordered .. Mirror] $ \kind -> run [show kind,n,"0","quiet"]
    ["combos",n] -> forM_ ["simple","unrelated","overlap"] $ \kind ->
      run [kind,n,"0","quiet"]
    ["long",n] -> do
      run ["simple",n,"0","quiet"]
      run ["soak",n,"500","quiet"]
    _ -> run args

run :: [String] -> IO ()
run args = do
  (rounds, layers, logging, mode) <- case args of
    [] -> pure (1000, 0, "quiet", Plain)
    [n] | Just k <- readMaybe n, k > 0 -> pure (k, 0, "quiet", Plain)
    [kind,n,l,m] | Just k <- readMaybe n, k > 0, Just x <- readMaybe l, x >= 0 ->
      case kind of
        _ | Just g <- readMaybe kind -> pure (k,x,m,GestureMode g)
        "profile" -> pure (k, x, m, Profile)
        "simple" | k `mod` 100 == 0 -> pure (k, x, m, Simple)
        "unrelated" -> pure (k, x, m, Unrelated)
        "overlap" -> pure (k, x, m, Overlap)
        "repeat" -> pure (k, x, m, Repeats)
        "caps-word" -> pure (k, x, m, Caps)
        "override" -> pure (k, x, m, Overrides)
        "chordal" -> pure (k, x, m, Chordal)
        "flow" -> pure (k, x, m, Flow)
        "quick-tap" -> pure (k, x, m, Quick)
        "leader" -> pure (k, x, m, Leader)
        "tri-layer" -> pure (k, x, m, Tri)
        "layer-lock" -> pure (k, x, m, Lock)
        "one-shot" -> pure (k, x, m, Shots)
        "dynamic-macro" -> pure (k, x, m, Dynamic)
        "mouse" -> pure (k, x, m, Mouse)
        "autocorrect" -> pure (k, x, m, Correction)
        "retro-tap" | k `mod` 100 == 0 -> pure (k, x, m, Retro)
        "auto-shift" | k `mod` 100 == 0 -> pure (k, x, m, Auto)
        "soak" | k `mod` 100 == 0 -> pure (k, x, m, Soak)
        _ -> fail "unknown mode or invalid rounds (simple, auto-shift, retro-tap and soak require multiples of 100)"
    _ -> fail "expected rounds, long|combos|gestures rounds, or simple|unrelated|overlap|repeat|caps-word|override|chordal|flow|auto-shift|quick-tap|retro-tap|leader|tri-layer|layer-lock|one-shot|dynamic-macro|mouse|autocorrect|profile|soak rounds extra-layers quiet|warn|debug"
  let baseline = isGesture || mode `elem` [Simple,Unrelated,Overlap,Repeats,Caps,Overrides,Chordal,Flow,Quick,Leader,Tri,Lock,Shots,Dynamic,Mouse,Correction]
      isGesture = case mode of GestureMode _ -> True; _ -> False
  print args
  (onInput, onOutput, report) <- if mode == Plain
    then pure (const (pure ()), const (pure ()), pure ())
    else if mode == Overlap then probes rounds KeyL KeyTab else probes rounds KeyB KeyY
  result <- timeout (max 300000000 (rounds * 1000)) $ withLogger logging $ \logger -> runRIO logger $ do
    let base | GestureMode g <- mode = let (text,_,_) = gesture g in text
             | mode == Simple = simpleConfig
             | mode == Shots = shotConfig
             | mode == Dynamic = dynamicConfig
             | mode == Mouse = mouseConfig
             | mode == Correction = correctionConfig
             | mode == Lock = lockConfig
             | mode == Tri = triConfig
             | mode == Leader = leaderConfig
             | mode == Retro = retroConfig
             | mode == Quick = quickConfig
             | mode == Auto = autoConfig
             | mode == Flow = flowConfig
             | mode == Chordal = chordalConfig
             | mode == Overrides = overrideConfig
             | mode == Caps = capsConfig
             | mode == Repeats = repeatConfig
             | baseline = simpleConfig <> comboRules
             | otherwise = config
    cfg <- either (throwString . show) joinConfigIO (parseTokens (base <> extraLayers layers))
    held <- newEmptyTMVarIO
    -- Buffered X must follow Escape. Wait for the actual hold action before
    -- releasing I, so the test never relies on a sleep to simulate a hold.
    let idleHold = mode `elem` [Auto,Retro]
        timed | idleHold = tap KeyI
              | otherwise = [mkPress KeyH] <> tap KeyA <> [mkRelease KeyH] <> tap KeyI
        output | mode == Auto = chord KeyLeftShift Key1
               | mode == Retro = tap KeyRightCtrl <> tap KeyD
               | otherwise = tap KeyEsc <> tap KeyX <> tap KeyRightCtrl
        signal = if mode == Auto then Key1 else KeyRightCtrl
        timers | baseline = 0
               | mode == Soak || idleHold = rounds `div` 100
               | otherwise = min rounds 1000
        stream chunk extra nested
          | idleHold = concat (replicate timers (concat (replicate 100 chunk) <> extra)) <> tap KeyF12
          | mode == Soak = concat (replicate timers (concat (replicate 100 chunk) <> extra <> nested)) <> tap KeyF12
          | otherwise = concat (replicate rounds chunk) <> concat (replicate timers extra) <> tap KeyF12
        keys = rounds * (length inputRound `div` 2) + timers * extraKeys + 1
        extraKeys | idleHold = 1
                  | mode == Soak = 6
                  | otherwise = 3
        remap e = e & keycode %~ \k -> case k of
          KeyA -> KeyX
          KeyB -> KeyY
          _ -> k
        inputRound | GestureMode g <- mode = let (_,input,_) = gesture g in input
                   | mode == Overlap = chords
                   | mode == Shots = shotInput
                   | mode == Dynamic = dynamicInput
                   | mode == Mouse = chord KeyA KeyS <> tap KeyD <> tap KeyB
                   | mode == Correction = correctionInput
                   | mode == Lock = lockInput
                   | mode == Tri = triInput
                   | mode == Leader = leaderInput
                   | mode == Retro = retroInput
                   | mode == Quick = quickInput
                   | mode == Auto = autoInput
                   | mode == Flow = flowInput
                   | mode == Chordal = chordalInput
                   | mode == Overrides = overrideInput
                   | mode == Caps = capsInput
                   | mode == Repeats = repeatInput
                   | otherwise = typed
        wantedRound | GestureMode g <- mode = let (_,_,out) = gesture g in out
                    | mode == Overlap = chordOutput
                    | mode == Shots = shotOutput
                    | mode == Dynamic = dynamicOutput
                    | mode == Mouse = tap KeyY
                    | mode == Correction = correctionOutput
                    | mode == Lock = lockOutput
                    | mode == Tri = triOutput
                    | mode == Leader = leaderOutput
                    | mode == Retro = retroOutput
                    | mode == Quick = quickOutput
                    | mode == Auto = autoOutput
                    | mode == Flow = flowOutput
                    | mode == Chordal = chordalOutput
                    | mode == Overrides = overrideOutput
                    | mode == Caps = capsOutput
                    | mode == Repeats = repeatOutput
                    | baseline = map remap typed
                    | otherwise = expected
    inputs <- newIORef (map record (stream inputRound timed overlap))
    outputs <- newIORef (stream wantedRound output overlapOutput)
    count <- newIORef (0 :: Int)
    done <- newEmptyTMVarIO
    src <- mkKeySource (pure ()) pure $ \() -> do
      remaining <- readIORef inputs
      case remaining of
        [] -> atomically retrySTM
        bytes:rest -> do
          writeIORef inputs rest
          case decode64 bytes of
            Right raw | Just e <- fromLinuxKeyEvent raw -> do
              when (e == mkRelease KeyI) $ atomically $ takeTMVar held
              liftIO $ onInput e
              pure e
            _ -> throwString "invalid virtual input"
    keyboard <- mkKeySink (pure ()) pure $ \() actual -> do
      remaining <- readIORef outputs
      n <- readIORef count
      case remaining of
        wanted:rest | actual == wanted -> do
          liftIO $ onOutput actual
          writeIORef outputs rest
          modifyIORef' count (+1)
          when (actual == mkPress signal) $ atomically $ putTMVar held ()
          when (null rest) $ atomically $ putTMVar done (n+1)
        _ -> throwString $ "output " <> show n <> ": expected " <>
          show (listToMaybe remaining) <> ", got " <> show actual
    pointer <- newIORef $ concat $ replicate rounds
      [P.ButtonEvent P.Primary Press,P.Motion 3 0,P.ButtonEvent P.Primary Release,P.Wheel 0 (-1)]
    let checkPointer actual = do
          readIORef pointer >>= \case
            wanted:rest | wanted == actual -> writeIORef pointer rest
            _ -> throwString ("unexpected mouse event " <> show actual)
          modifyIORef' count (+1)
        snk | mode == Mouse = (`withPointer` checkPointer) <$> keyboard
            | otherwise = keyboard
        app = AppCfg snk src (_km cfg) (_fstL cfg) (_flt cfg) False 0 (fromIntegral <$> _ksd cfg) (_combos cfg) (_needsHistory cfg) (_overridePlan cfg) (_needsFlow cfg) (_needsQuickTap cfg) (_needsSwap cfg) (_needsKeyLock cfg) (_needsLeader cfg) (_layerRules cfg) (_needsOneShot cfg) (_corrections cfg)
                     (_repeatIgnore cfg)
    panel <- liftIO $ lookupEnv "KMONAD_BENCH_STATUS"
    control <- liftIO $ lookupEnv "KMONAD_BENCH_CONTROL"
    let emit = void . evaluate . encodeUtf8
        idle = Control (atomically retrySTM) emit (pure (_km cfg)) mempty
        execute = runRuntime (idle <$ guard (control == Just "1"))
                             (emit <$ guard (panel == Just "1")) Nothing
    start <- liftIO getMonotonicTimeNSec
    total <- either (const (throwString "loop exited early")) pure =<<
      race (execute app) (atomically $ takeTMVar done)
    end <- liftIO getMonotonicTimeNSec
    when (mode == Mouse) $ readIORef pointer >>= \remaining ->
      unless (null remaining) (throwString "missing mouse events")
    pure (keys, total, fromIntegral (end-start) / 1e9 :: Double)
  case result of
    Nothing -> fail "typing timed out"
    Just (keys, events, seconds) -> do
      report
      putStrLn $ "keystrokes/s: " <> show (fromIntegral keys / seconds)
      putStrLn $ show keys <> " keystrokes, " <> show events <> " outputs verified in " <> show seconds <> " s"

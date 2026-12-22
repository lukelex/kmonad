{-# LANGUAGE NoImplicitPrelude, OverloadedStrings #-}
-- cabal bench typing --benchmark-options='200000 +RTS -N2 -s'
-- cabal bench typing --benchmark-options='profile 200000 500 warn +RTS -N2 -s'
-- cabal bench typing --benchmark-options='soak 1000000 500 warn +RTS -N2 -s'
module Main where

import GHC.Clock (getMonotonicTimeNSec)
import KMonad.App.Main (runApp)
import KMonad.App.Types
import KMonad.Args.Joiner (joinConfigIO)
import KMonad.Args.Parser (parseTokens)
import KMonad.Args.Types (CfgToken(..))
import KMonad.Keyboard.IO.Linux.DeviceSource (decode64)
import KMonad.Keyboard.IO.Linux.Types
import KMonad.Prelude
import Profile
import qualified RIO.ByteString as B
import System.Environment (getArgs)
import System.IO (putStrLn)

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
  , "(defsrc a b c d e g)"
  , "(deflayer base x y c d e g)"
  ]

data Mode = Plain | Profile | Soak | Simple deriving Eq

main :: IO ()
main = do
  args <- getArgs
  case args of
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
        "profile" -> pure (k, x, m, Profile)
        "simple" | k `mod` 100 == 0 -> pure (k, x, m, Simple)
        "soak" | k `mod` 100 == 0 -> pure (k, x, m, Soak)
        _ -> fail "expected profile or soak (soak rounds must be a multiple of 100)"
    _ -> fail "expected rounds, long rounds, or simple|profile|soak rounds extra-layers quiet|warn|debug"
  putStrLn $ (if mode == Simple then "simple" else "complex") <> ", extra layers: " <> show layers
  (onInput, onOutput, report) <- if mode == Plain
    then pure (const (pure ()), const (pure ()), pure ())
    else probes rounds
  result <- timeout (max 300000000 (rounds * 1000)) $ withLogger logging $ \logger -> runRIO logger $ do
    let base = if mode == Simple then simpleConfig else config
    cfg <- either (throwString . show) joinConfigIO (parseTokens (base <> extraLayers layers))
    held <- newEmptyTMVarIO
    -- Buffered X must follow Escape. Wait for the actual hold action before
    -- releasing I, so the test never relies on a sleep to simulate a hold.
    let timed = [mkPress KeyH] <> tap KeyA <> [mkRelease KeyH] <> tap KeyI
        output = tap KeyEsc <> tap KeyX <> tap KeyRightCtrl
        timers | mode == Simple = 0
               | mode == Soak = rounds `div` 100
               | otherwise = min rounds 1000
        stream chunk extra nested
          | mode == Soak = concat (replicate timers (concat (replicate 100 chunk) <> extra <> nested)) <> tap KeyF12
          | otherwise = concat (replicate rounds chunk) <> concat (replicate timers extra) <> tap KeyF12
        keys = rounds * 10 + timers * (if mode == Soak then 6 else 3) + 1
        remap e = e & keycode %~ \k -> case k of
          KeyA -> KeyX
          KeyB -> KeyY
          _ -> k
        wantedRound = if mode == Simple then map remap typed else expected
    inputs <- newIORef (map record (stream typed timed overlap))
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
    snk <- mkKeySink (pure ()) pure $ \() actual -> do
      remaining <- readIORef outputs
      n <- readIORef count
      case remaining of
        wanted:rest | actual == wanted -> do
          liftIO $ onOutput actual
          writeIORef outputs rest
          modifyIORef' count (+1)
          when (actual == mkPress KeyRightCtrl) $ atomically $ putTMVar held ()
          when (null rest) $ atomically $ putTMVar done (n+1)
        _ -> throwString $ "output " <> show n <> ": expected " <>
          show (listToMaybe remaining) <> ", got " <> show actual
    let app = AppCfg snk src (_km cfg) (_fstL cfg) (_flt cfg) False 0 (fromIntegral <$> _ksd cfg) (_combos cfg)
    start <- liftIO getMonotonicTimeNSec
    total <- either (const (throwString "loop exited early")) pure =<<
      race (runApp app) (atomically $ takeTMVar done)
    end <- liftIO getMonotonicTimeNSec
    pure (keys, total, fromIntegral (end-start) / 1e9 :: Double)
  case result of
    Nothing -> fail "typing timed out"
    Just (keys, events, seconds) -> do
      report
      putStrLn $ "keystrokes/s: " <> show (fromIntegral keys / seconds)
      putStrLn $ show keys <> " keystrokes, " <> show events <> " outputs verified in " <> show seconds <> " s"

{-# LANGUAGE NoImplicitPrelude, OverloadedStrings #-}
module Profile (extraLayers, withLogger, probes) where

import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (getRTSStats, getRTSStatsEnabled, gc, gcdetails_live_bytes)
import KMonad.Keyboard
import KMonad.Prelude
import qualified RIO.Map as M
import qualified RIO.Text as T
import System.IO (putStrLn)
import System.Mem (performGC)

-- Extra layers exercise parsing and initialization without changing the trace.
extraLayers :: Int -> Text
extraLayers n
  | n == 0 = ""
  | otherwise = unlines $
      ("(defsrc :name wide " <> keys <> ")") :
      ["(deflayer extra" <> tshow i <> " :source wide " <> keys <> ")" | i <- [1..n]]
 where
  keys = T.unwords $ map T.singleton (['a'..'z'] <> ['0'..'9']) <>
    ["f" <> tshow i | i <- [1..12 :: Int]]

withLogger :: String -> (LogFunc -> IO a) -> IO a
withLogger "quiet" run = run mempty
withLogger mode run = do
  level <- case mode of
    "warn" -> pure LevelWarn
    "debug" -> pure LevelDebug
    _ -> fail "expected quiet, warn or debug"
  withFile "/dev/null" WriteMode $ \h -> do
    options <- logOptionsHandle h False
    withLogFunc (setLogMinLevel level options) run

memory :: Int -> IO ()
memory n = do
  performGC
  putStrLn $ "round " <> show n
  enabled <- getRTSStatsEnabled
  when enabled $ do
    stats <- getRTSStats
    putStrLn $ "live heap bytes: " <> show (gcdetails_live_bytes (gc stats))
  status <- readFileUtf8 "/proc/self/status"
  forM_ (lines status) $ \line ->
    when (any (`T.isPrefixOf` line) ["VmRSS:", "VmHWM:"]) $ putStrLn (unpack line)

-- B -> Y occurs exactly once per round. A bounded queue pairs timestamps
-- across the receiver and emitter without retaining the event history.
probes :: Int -> IO (KeyEvent -> IO (), KeyEvent -> IO (), IO ())
probes rounds = do
  timestamps <- newEmptyTMVarIO
  histogram <- newIORef M.empty
  samples <- newIORef 0
  let input e = when (e == mkPress KeyB) $
        getMonotonicTimeNSec >>= atomically . putTMVar timestamps
      output e = when (e == mkPress KeyY) $ do
        now <- getMonotonicTimeNSec
        start <- atomically $ takeTMVar timestamps
        let micros = (now - start) `div` 1000
        modifyIORef' histogram (M.insertWith (+) micros (1 :: Int))
        modifyIORef' samples (+1)
        n <- readIORef samples
        when (n == 1 || n `mod` max 1 (rounds `div` 5) == 0) $ memory n
      report = do
        n <- readIORef samples
        unless (n == rounds) $ fail "missing latency samples"
        buckets <- M.toAscList <$> readIORef histogram
        let quantile k ((us,freq):rest)
              | k <= freq = us
              | otherwise = quantile (k - freq) rest
            quantile _ [] = error "empty histogram"
        forM_ [50,95,99] $ \p ->
          putStrLn $ "p" <> show p <> ": " <>
            show (quantile ((n*p + 99) `div` 100) buckets) <> " us"
  pure (input, output, report)

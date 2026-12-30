{-# LANGUAGE NoImplicitPrelude, OverloadedStrings #-}
module Profile (extraLayers, withLogger, probes) where

import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (getRTSStats, getRTSStatsEnabled, gc, gcdetails_live_bytes, allocated_bytes, gc_elapsed_ns)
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
  putStrLn $ "round " <> show n
  enabled <- getRTSStatsEnabled
  when enabled $ do
    stats <- getRTSStats
    putStrLn $ "live heap bytes: " <> show (gcdetails_live_bytes (gc stats))
  status <- readFileUtf8 "/proc/self/status"
  forM_ (lines status) $ \line ->
    when (any (`T.isPrefixOf` line) ["VmRSS:", "VmHWM:"]) $ putStrLn (unpack line)

-- The selected mapping occurs exactly once per round. A bounded queue pairs timestamps
-- across the receiver and emitter without retaining the event history.
probes :: Int -> Keycode -> Keycode -> IO (KeyEvent -> IO (), KeyEvent -> IO (), IO ())
probes rounds fromKey toKey = do
  timestamps <- newEmptyTMVarIO
  histogram <- newIORef M.empty
  window <- newIORef M.empty
  enabled <- getRTSStatsEnabled
  let snapshot = do
        t <- getMonotonicTimeNSec
        stats <- if enabled then Just <$> getRTSStats else pure Nothing
        pure (t,stats)
  previous <- newIORef Nothing
  samples <- newIORef 0
  let input e = when (e == mkPress fromKey) $
        getMonotonicTimeNSec >>= atomically . putTMVar timestamps
      output e = when (e == mkPress toKey) $ do
        now <- getMonotonicTimeNSec
        start <- atomically $ takeTMVar timestamps
        let micros = (now - start) `div` 1000
        modifyIORef' histogram (M.insertWith (+) micros (1 :: Int))
        modifyIORef' window (M.insertWith (+) micros (1 :: Int))
        modifyIORef' samples (+1)
        n <- readIORef samples
        when (n == 1 || n == rounds || n `mod` max 1 (rounds `div` 5) == 0) $ do
          (end,stats) <- snapshot
          -- allocated_bytes only includes allocations through the last GC.
          -- Close the nursery at both window boundaries; measure elapsed
          -- time and GC cost before this diagnostic collection.
          performGC
          allocated <- if enabled then allocated_bytes <$> getRTSStats else pure 0
          prior <- readIORef previous
          forM_ prior $ \(i,(begin,old)) -> do
            let elapsed = fromIntegral (end-begin) :: Double
                count = fromIntegral (n-i) :: Double
            putStrLn $ "window through round " <> show n <> ", rounds/s: " <> show (count*1e9/elapsed)
            forM_ ((,) <$> old <*> stats) $ \(a,b) -> do
              putStrLn $ "allocated bytes/round: " <> show (fromIntegral (allocated-allocated_bytes a)/count)
              putStrLn $ "GC %: " <> show (100 * fromIntegral (gc_elapsed_ns b-gc_elapsed_ns a)/elapsed)
            readIORef window >>= percentiles (n-i)
          writeIORef window M.empty
          memory n
          snapshot >>= \s -> writeIORef previous (Just (n,s))
      report = do
        n <- readIORef samples
        unless (n == rounds) $ fail "missing latency samples"
        putStrLn "whole session latency:"
        readIORef histogram >>= percentiles n
      percentiles n hist = do
        let buckets = M.toAscList hist
        let quantile k ((us,freq):rest)
              | k <= freq = us
              | otherwise = quantile (k - freq) rest
            quantile _ [] = error "empty histogram"
        forM_ [("50",500),("95",950),("99",990),("99.9",999)] $ \(pct,permille) ->
          putStrLn $ "p" <> pct <> ": " <>
            show (quantile ((n*permille + 999) `div` 1000) buckets) <> " us"
  pure (input, output, report)

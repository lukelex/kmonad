{-# LANGUAGE CPP, OverloadedStrings #-}
module Main where

import KMonad.Prelude
import KMonad.Keyboard
import KMonad.Keyboard.IO
import Foreign.C.Types (CInt(..))
import qualified Control.Exception as E
#ifdef TEST_MAC
import KMonad.Keyboard.IO.Mac.IOKitSource
import KMonad.Keyboard.IO.Mac.KextSink
#else
import KMonad.Keyboard.IO.Windows.LowLevelHookSource
import KMonad.Keyboard.IO.Windows.SendEventSink
#endif

foreign import ccall "configure" configure :: CInt -> IO ()
foreign import ccall "close_count" closes :: IO CInt
foreign import ccall "write_count" writes :: IO CInt
foreign import ccall "reset_count" resets :: IO CInt

source :: RIO LogFunc (Acquire KeySource)
sink :: RIO LogFunc (Acquire KeySink)
#ifdef TEST_MAC
source = iokitSerialSource 123 456 "00é"
sink = kextSink
#else
source = llHook
sink = sendEventKeySink (Just (60000, 100))
#endif

checkCount :: IO CInt -> CInt -> IO ()
checkCount get expected = do
  actual <- get
  unless (expected == actual) $ fail ("count mismatch: " <> show (expected, actual))

expectFailure :: IO () -> IO ()
expectFailure action = do
  result <- E.try action :: IO (Either E.SomeException ())
  case result of
    Left _ -> pure ()
    Right () -> fail "expected native error to reach caller"

main :: IO ()
main = do
  let run :: RIO LogFunc a -> IO a
      run = runRIO (mempty :: LogFunc)
  src <- run source
  snk <- run sink
  configure 0
  with src $ \s -> with snk $ \out ->
    for_ [mkPress KeyA, mkRelease KeyA] $ \expected -> do
      event <- run (awaitKey s)
      unless (event == expected) $ fail "input ABI or event order"
      run (emitKey out event)
  checkCount closes 1
  checkCount writes 2
  configure 1
  expectFailure $ with src $ const (pure ())
  checkCount closes 0
  configure 2
  expectFailure $ with src $ \s -> void $ run (awaitKey s)
  checkCount closes 1
  configure 3
  with src $ \s -> withAsync (run (awaitKey s)) $ \reader -> do
    threadDelay 30000
    cancel reader
  checkCount closes 1
  configure 4
  expectFailure $ with snk $ \out -> run (emitKey out (mkPress KeyA))
  checkCount writes 0
  configure 5
#ifdef TEST_MAC
  expectFailure $ with src $ const (pure ())
  checkCount closes 1
#else
  expectFailure $ with snk $ \out -> run (emitKey out (mkPress KeyA))
  checkCount resets 1
  checkCount writes 1
#endif

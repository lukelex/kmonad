{-# LANGUAGE CPP #-}
module KMonad.Test.Config (cfg, build, layer, message, withConfigFile) where

import KMonad.Args.Joiner (joinConfigIO)
import KMonad.Args.Types
import KMonad.Keyboard
import KMonad.Prelude
import RIO.Directory (getTemporaryDirectory, removeFile)
import qualified System.IO as IO

-- Close the handle before reopening the fixture through the real file loader.
withConfigFile :: Text -> (FilePath -> IO a) -> IO a
withConfigFile contents runFixture = do
  dir <- getTemporaryDirectory
  bracket (IO.openTempFile dir "kmonad-test.kbd") (removeFile . fst) $ \(path,h) -> do
    IO.hClose h
    writeFileUtf8 path contents
    runFixture path

cfg :: KExpr
cfg = KDefCfg
#ifdef linux_HOST_OS
  [SIToken (KDeviceSource "unused" False), SOToken (KUinputSink "test" Nothing)]
#elif defined(mingw32_HOST_OS)
  [SIToken KLowLevelHookSource, SOToken (KSendEventSink Nothing)]
#else
  [SIToken (KIOKitSource Nothing), SOToken KKextSink]
#endif

build :: [KExpr] -> IO CfgToken
build ls = runRIO (mempty :: LogFunc) $
  joinConfigIO (cfg : KDefSrc (DefSrc Nothing [KEmit KeyA]) : ls)

layer :: Text -> DefButton -> KExpr
layer n b = KDefLayer (DefLayer n [LButton b])

message :: String -> SomeException -> Bool
-- Compare the underlying message without GHC 9.10's exception context.
message s (SomeException e) = displayException e == s

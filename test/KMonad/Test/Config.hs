{-# LANGUAGE CPP #-}
module KMonad.Test.Config (cfg, build, layer, message) where

import KMonad.Args.Joiner (joinConfigIO)
import KMonad.Args.Types
import KMonad.Keyboard
import KMonad.Prelude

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

{-# LANGUAGE CPP #-}
module KMonad.ArgsSpec (spec) where

import KMonad.Args.Joiner (joinConfigIO)
import KMonad.Keyboard (Keycode(KeyA))
import KMonad.Args.Parser (parseTokens)
import KMonad.Args.Types
import KMonad.Prelude

import Test.Hspec

spec :: Spec
spec = do
  it "parses a macOS registry-ID selector" $
    parseTokens "(defcfg input (iokit-registry-id 42))"
      `shouldBe` Right [KDefCfg [SIToken (KIOKitRegistryID 42)]]

  describe "joining layers" $ do
    let cfg = KDefCfg
#ifdef linux_HOST_OS
          [SIToken (KDeviceSource "unused" False), SOToken (KUinputSink "test" Nothing)]
#elif defined(mingw32_HOST_OS)
          [SIToken KLowLevelHookSource, SOToken (KSendEventSink Nothing)]
#else
          [SIToken (KIOKitSource Nothing), SOToken KKextSink]
#endif
        build ls = runRIO (mempty :: LogFunc) $
          joinConfigIO (cfg : KDefSrc (DefSrc Nothing [KEmit KeyA]) : ls)
        layer n b = KDefLayer (DefLayer n [LButton b])
        named n = layer n (KEmit KeyA)
        message s = (== s) . displayException :: SomeException -> Bool
    it "allows forward references and keeps the first layer as base" $
      (_fstL <$> build [layer "z" (KLayerToggle "a"), named "a"]) `shouldReturn` "z"
    it "reports the first duplicate before resolving references" $
      build [layer "z" (KLayerSwitch "missing"), named "a", named "z", named "a"]
        `shouldThrow` message "Multiple layers of the same name: z"
    forM_ [KLayerToggle, KLayerSwitch, KLayerAdd, KLayerRem, KLayerDelay 10, KLayerNext] $ \ref ->
      it ("rejects " <> show (ref "missing")) $
        build [layer "base" (ref "missing")]
          `shouldThrow` message "Reference to non-existent layer: missing"

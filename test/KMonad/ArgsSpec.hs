{-# LANGUAGE CPP #-}
module KMonad.ArgsSpec (spec) where

import KMonad.Args.Joiner (joinConfigIO)
import KMonad.App.Main (runApp)
import KMonad.App.Types (AppCfg(..))
import KMonad.Keyboard
import qualified KMonad.Util.LayerStack as L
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
        custom settings = KDefLayer (DefLayer "base" settings)
        src = KDefSrc (DefSrc (Just "other") [KBlock, KEmit KeyB])
        selected b = custom [LSrcName "other", LButton b, LButton (KEmit KeyA)]
    it "binds only the named source's non-blocked positions" $ do
      c <- build [src, selected (KEmit KeyC)]
      isJust (_km c ^? L.inLayer "base" KeyB) `shouldBe` True
      isJust (_km c ^? L.inLayer "base" KeyA) `shouldBe` False
    it "validates buttons even at blocked source positions" $
      build [src, selected (KLayerToggle "missing")]
        `shouldThrow` message "Reference to non-existent layer: missing"
    it "omits transparent bindings" $ do
      c <- build [layer "base" KTrans]
      isJust (_km c ^? L.inLayer "base" KeyA) `shouldBe` False
    it "applies the layer's implicit-around override" $
      build [custom [LImplArnd IADisabled, LButton (KAroundImplicit KBlock KBlock)]]
        `shouldThrow` message "Implicit around via `A` or `S-a` are disabled in your config"
    forM_ [(LSrcName "other", "source"), (LImplArnd IADisabled, "implicit-around")] $ \(s, name) ->
      it ("rejects duplicate " <> name) $
        build [custom [s,s]] `shouldThrow` message ("Duplicate setting in 'deflayer 'base': " <> name)
    let nested = message "Encountered 'Transparent' outside of top-level layer"
    forM_ [KTapNext, KTapNextRelease, KTapNextPress, KAround, KAroundOnly,
           KAroundWhenAlone, KBeforeAfterNext, KTapHold 20, KAroundNextTimeout 20] $ \make ->
      it ("validates both arguments of " <> show (make KBlock KBlock)) $ do
        build [layer "base" (make KTrans KBlock)] `shouldThrow` nested
        build [layer "base" (make KBlock KTrans)] `shouldThrow` nested
    forM_ [KTapHoldNext, KTapHoldNextRelease, KTapHoldNextPress] $ \make ->
      it ("validates optional timeout bindings of " <> show (make 20 KBlock KBlock Nothing)) $ do
        build [layer "base" (make 20 KBlock KBlock (Just KTrans))] `shouldThrow` nested
        (_fstL <$> build [layer "base" (make 20 KBlock KBlock Nothing)]) `shouldReturn` "base"
    forM_ [True, False] $ \fallthrough ->
      it ("pairs releases across layer changes with fallthrough " <> show fallthrough) $ do
        let bindings n buttons = KDefLayer (DefLayer n (map LButton buttons))
        c <- runRIO (mempty :: LogFunc) $ joinConfigIO
          [cfg, KDefSrc (DefSrc Nothing (map KEmit [KeyA,KeyB,KeyC])),
           bindings "base" [KEmit KeyX, KLayerToggle "nav", KEmit KeyZ],
           bindings "nav" [KEmit KeyY, KTrans, KTrans]]
        let tap k = [mkPress k, mkRelease k]
        input <- newIORef ([mkPress KeyA, mkPress KeyA, mkPress KeyB, mkRelease KeyA]
                           <> tap KeyA <> [mkRelease KeyB] <> tap KeyD <> tap KeyC)
        output <- newIORef []
        done <- newEmptyTMVarIO
        result <- timeout 2000000 $ runRIO (mempty :: LogFunc) $ do
          source <- mkKeySource (pure ()) pure $ \() -> readIORef input >>= \case
            [] -> atomically retrySTM
            e:es -> writeIORef input es $> e
          sink <- mkKeySink (pure ()) pure $ \() e -> do
            modifyIORef' output (e:)
            when (e == mkRelease KeyZ) $ atomically $ putTMVar done ()
          let app = AppCfg sink source (_km c) (_fstL c) fallthrough False 0 Nothing
          race (runApp app) (atomically $ takeTMVar done)
        result `shouldBe` Just (Right ())
        reverse <$> readIORef output `shouldReturn`
          (tap KeyX <> tap KeyY <> (if fallthrough then tap KeyD else []) <> tap KeyZ)
    it "allows forward references and keeps the first layer as base" $
      (_fstL <$> build [layer "z" (KLayerToggle "a"), named "a"]) `shouldReturn` "z"
    it "reports the first duplicate before resolving references" $
      build [layer "z" (KLayerSwitch "missing"), named "a", named "z", named "a"]
        `shouldThrow` message "Multiple layers of the same name: z"
    forM_ [KLayerToggle, KLayerSwitch, KLayerAdd, KLayerRem, KLayerDelay 10, KLayerNext] $ \ref ->
      it ("rejects " <> show (ref "missing")) $
        build [layer "base" (ref "missing")]
          `shouldThrow` message "Reference to non-existent layer: missing"

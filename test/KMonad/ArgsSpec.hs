module KMonad.ArgsSpec (spec) where

import KMonad.Args.Parser (parseTokens)
import KMonad.Args.Joiner (joinConfigIO)
import KMonad.Args.Types
import KMonad.Prelude
import System.Info (os)
import Data.List (isPrefixOf)

import Test.Hspec

spec :: Spec
spec = describe "desktop input selectors" $ do
  it "parses a registry-ID selector" $
    parseTokens "(defcfg input (iokit-registry-id 42))"
      `shouldBe` Right [KDefCfg [SIToken (KIOKitRegistryID 42)]]

  it "preserves leading zeroes and quoted characters in serials" $
    parseTokens "(defcfg input (iokit-serial 123 65535 \"001\\\"A\"))"
      `shouldBe` Right [KDefCfg [SIToken (KIOKitSerial 123 65535 "001\"A")]]

  it "rejects invalid selectors instead of wrapping or widening them" $
    for_ [ "iokit-registry-id 0", "iokit-registry-id 18446744073709551617"
         , "iokit-serial 65536 1 \"a\"", "iokit-serial 1 -1 \"a\""
         , "iokit-serial 1 2 \"\"", "iokit-serial 1 2 \"a\\NULb\""
         , "iokit-serial 1 2", "iokit-serial 1 2 \"a\" 3"
         ] $ \s -> case parseTokens ("(defcfg input (" <> s <> "))") of
           Left _ -> pure ()
           Right result -> expectationFailure $ "accepted " <> show result

  it "preserves the full registry ID and Unicode serial" $ do
    parseTokens "(defcfg input (iokit-registry-id 18446744073709551615))"
      `shouldBe` Right [KDefCfg [SIToken (KIOKitRegistryID maxBound)]]
    parseTokens "(defcfg input (iokit-serial 0 0 \"É 00\\\\x\"))"
      `shouldBe` Right [KDefCfg [SIToken (KIOKitSerial 0 0 "É 00\\x")]]

  it "does not interpret arguments to the Windows global hook as selectors" $
    case parseTokens "(defcfg input (low-level-hook 1))" of
      Left _ -> pure ()
      Right result -> expectationFailure $ "accepted " <> show result

  for_ [ ("darwin", "(iokit-name)", "(kext)")
       , ("darwin", "(iokit-name \"Model\")", "(kext)")
       , ("darwin", "(iokit-registry-id 123456)", "(kext)")
       , ("darwin", "(iokit-serial 123 456 \"001A\")", "(kext)")
       , ("mingw32", "(low-level-hook)", "(send-event-sink)")
       , ("linux", "(device-file \"/no/such/device\")", "(uinput-sink \"Test\")")
       ] $ \(platform, source, sink) ->
    it ("joins only on the native OS without opening " <> unpack source) $ do
      let config = "(defcfg input " <> source <> " output " <> sink <>
                   ")(defsrc a lsft)(deflayer base b lsft)"
      case parseTokens config of
        Left err -> expectationFailure $ show err
        Right tokens -> do
          let dryRun = runRIO (mempty :: LogFunc) $ do
                cfg <- joinConfigIO tokens
                liftIO $ do
                  void $ _snk cfg mempty
                  void $ _src cfg mempty
          if platform == os then dryRun
          else dryRun `shouldThrow` (\err ->
            "Not available under this OS" `isPrefixOf` show (err :: SomeException))

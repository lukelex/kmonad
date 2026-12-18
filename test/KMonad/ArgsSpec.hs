module KMonad.ArgsSpec (spec) where

import KMonad.Args.Parser (parseTokens)
import KMonad.Args.Types
import KMonad.Prelude

import Test.Hspec

spec :: Spec
spec = describe "macOS IOKit input selectors" $ do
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

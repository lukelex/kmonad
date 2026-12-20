module KMonad.AliasSpec (spec) where

import KMonad.Args.Types
import KMonad.Keyboard
import KMonad.Prelude
import KMonad.Test.Config
import qualified KMonad.Util.LayerStack as L
import Test.Hspec
import Test.QuickCheck (NonNegative(..), property)

spec :: Spec
spec = do
  let joinAliases defs = build [KDefAlias defs, layer "base" (KRef "start")]
  it "resolves forward chains and shared tails to the terminal binding" $
    property $ \(NonNegative steps) transparent -> do
      let names = "start" : map tshow [1 :: Int .. steps]
          end = if transparent then KTrans else KEmit KeyB
          defs = zip names (map KRef (drop 1 names) <> [end])
      c <- build [KDefAlias (("other", KRef "start"):defs),
                  layer "base" (KRef "start"), layer "alt" (KRef "other")]
      forM_ ["base","alt"] $ \n ->
        isNothing (_km c ^? L.inLayer n KeyA) `shouldBe` transparent
  it "reports duplicate aliases before missing references" $
    joinAliases [("start", KRef "missing"), ("start", KBlock)]
      `shouldThrow` message "Multiple aliases of the same name: start"
  it "reports a missing target through a chain" $
    joinAliases [("start", KRef "next"), ("next", KRef "missing")]
      `shouldThrow` message "Reference to non-existent alias: missing"
  it "rejects self references" $
    joinAliases [("start", KRef "start")]
      `shouldThrow` message "Aliases references itself in a loop: start"
  it "rejects mutual references" $
    joinAliases [("start", KRef "next"), ("next", KRef "start")]
      `shouldThrow` \e -> any (\n -> message ("Aliases references itself in a loop: " <> n) e) ["start","next"]

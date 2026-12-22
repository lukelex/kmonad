module KMonad.LayerRulesSpec (spec) where

import KMonad.Args.Types
import KMonad.Keyboard
import qualified KMonad.Model.LayerRules as Rules
import KMonad.Prelude hiding (both,first,second)
import KMonad.Test.Config
import KMonad.Test.Input
import Test.Hspec
import Test.QuickCheck (property,forAll,shuffle)

spec :: Spec
spec = do
  let compile = either (error . unpack) id . Rules.compile
      tri = ("low","high","adjust")
      derive = Rules.derive (compile [tri]) "base"
      base = "(deftri low high adjust) (defsrc a b c j k z) " <>
        "(deflayer base (layer-toggle low) (layer-toggle high) (layer-toggle extra) j k z) " <>
        "(deflayer low _ _ _ left _ _) (deflayer high _ _ _ right _ _) " <>
        "(deflayer adjust _ _ _ home _ _) (deflayer extra _ _ _ end _ _)"
      run text keys = checkApp text (map Right keys)
      nest k xs = [mkPress k] <> xs <> [mkRelease k]
      both = nest KeyA . nest KeyB
  it "validates all names and rejects ambiguous or recursive definitions" $ do
    let load rules = build (map (`layer` KBlock) ["base","low","high","adjust"] <> rules)
    forM_ [KDefTri "missing" "low" "high",KDefTri "low" "missing" "high",KDefTri "low" "high" "missing"] $ \r ->
      load [r] `shouldThrow` message "Reference to non-existent layer: missing"
    load [KDefTri "low" "low" "adjust"] `shouldThrow` message "Invalid deftri: prerequisites must be distinct"
    load [KDefTri "low" "high" "adjust",KDefTri "high" "low" "adjust"]
      `shouldThrow` message "Invalid deftri: duplicate target"
    load [KDefTri "low" "adjust" "high",KDefTri "low" "high" "adjust"]
      `shouldThrow` message "Invalid deftri: cyclic dependency"
    load [KDefTri "low" "high" "low"] `shouldThrow` message "Invalid deftri: cyclic dependency"
  it "orders chains by dependency and peers by declaration" $
    Rules.derive (compile [("adjust","extra","final"),tri,("low","high","peer")])
      "base" ["extra","high","low"] `shouldBe` ["final","extra","adjust","peer","high","low"]
  it "keeps one target above both prerequisites in every explicit ordering" $ property $
    forAll (shuffle ["extra","low","high","adjust"]) $ \xs ->
      let result = derive xs
      in filter (/= "adjust") result == filter (/= "adjust") xs &&
         length result == length xs && listToMaybe (dropWhile (== "extra") result) == Just "adjust"
  it "handles both activation orders and both release orders" $
    forM_ [(KeyA,KeyB),(KeyB,KeyA)] $ \(first,second) ->
      forM_ [(KeyA,KeyB,KeyRight),(KeyB,KeyA,KeyLeft)] $ \(up,lastUp,remaining) ->
        run base ([mkPress first,mkPress second] <> tap KeyJ <> [mkRelease up] <> tap KeyJ <>
                  [mkRelease lastUp] <> tap KeyJ) (concatMap tap [KeyHome,remaining,KeyJ])
  it "preserves an unrelated overlay and transparent fallthrough" $
    run base (both (nest KeyC (tap KeyJ) <> tap KeyK <> tap KeyJ))
      (concatMap tap [KeyEnd,KeyK,KeyHome])
  it "releases the original binding after derivation ends" $
    run base (both [mkPress KeyJ] <> [mkRelease KeyJ] <> tap KeyJ) (tap KeyHome <> tap KeyJ)
  it "keeps an explicit target after the prerequisites are released" $
    run ("(deftri low high adjust) (defsrc a b c j z) " <>
         "(deflayer base (layer-toggle low) (layer-toggle high) (layer-toggle adjust) j z)" <>
         "(deflayer low _ _ _ _ _) (deflayer high _ _ _ _ _) (deflayer adjust _ _ _ home _)")
      (nest KeyC (both (tap KeyJ) <> tap KeyJ) <> tap KeyJ) (concatMap tap [KeyHome,KeyHome,KeyJ])
  it "updates derivation when switching the base layer" $
    run ("(deftri base low adjust) (defsrc a b j z) (deflayer base (layer-toggle low) (layer-switch other) j z)" <>
         "(deflayer other _ _ j z) (deflayer low _ _ left _) (deflayer adjust _ _ home _)")
      (nest KeyA (tap KeyJ <> tap KeyB <> tap KeyJ)) (tap KeyHome <> tap KeyLeft)
  it "scopes combos to the effective top layer" $
    run (base <> " (defcombo 500 :layer adjust (j k) esc)")
      (both (nest KeyJ (tap KeyK))) (tap KeyEsc)

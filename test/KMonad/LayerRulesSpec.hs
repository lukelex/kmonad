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
  describe "layer-lock" $ do
    let config = "(deftri low high adjust) (defsrc a b c d f j k z) " <>
          "(deflayer base (layer-toggle low) (layer-toggle high) (layer-lock) (layer-lock low) (layer-lock high) j k z) " <>
          "(deflayer low _ _ _ _ _ left _ _) (deflayer high _ _ _ _ _ right _ _) " <>
          "(deflayer adjust _ _ _ _ _ home _ _)"
        keys = concatMap tap
    it "rejects unknown named targets" $
      build [layer "base" (KLayerLock (Just "missing"))]
        `shouldThrow` message "Reference to non-existent layer: missing"
    it "ignores an unnamed lock with only the base active" $
      run config (keys [KeyC,KeyJ]) (tap KeyJ)
    it "pins a held overlay after release, then unlocks it" $
      run config (nest KeyA (tap KeyC) <> keys [KeyJ,KeyC,KeyJ]) (keys [KeyLeft,KeyJ])
    it "keeps a hold active when unlocking before release" $
      run config (nest KeyA (keys [KeyC,KeyC,KeyJ]) <> tap KeyJ) (keys [KeyLeft,KeyJ])
    it "keeps a newly held overlay after clearing an older lock" $
      run config (tap KeyD <> nest KeyA (keys [KeyD,KeyJ]) <> tap KeyJ) (keys [KeyLeft,KeyJ])
    it "pins the derived layer after both prerequisites go up" $
      run config ([mkPress KeyA,mkPress KeyB] <> tap KeyC <> [mkRelease KeyA,mkRelease KeyB] <>
        keys [KeyJ,KeyC,KeyJ]) (keys [KeyHome,KeyJ])
    it "retains stack priority on release of a locked lower overlay" $
      run ("(defsrc a b c j z) (deflayer base (layer-toggle low) (layer-toggle high) (layer-lock low) j z)" <>
           "(deflayer low _ _ _ left _) (deflayer high _ _ _ right _)")
        ([mkPress KeyA,mkPress KeyB] <> tap KeyC <> [mkRelease KeyA] <> tap KeyJ <>
         [mkRelease KeyB] <> keys [KeyJ,KeyC,KeyJ]) (keys [KeyRight,KeyLeft,KeyJ])
    it "removes a lock while a derived reason remains" $
      run config (both (keys [KeyC,KeyC,KeyJ]) <> tap KeyJ) (keys [KeyHome,KeyJ])
    it "can lock both prerequisites independently and unlock either first" $
      forM_ [(KeyD,KeyF,KeyRight),(KeyF,KeyD,KeyLeft)] $ \(up,lastUp,remaining) ->
        run config (keys [KeyD,KeyF,KeyJ,up,KeyJ,lastUp,KeyJ]) (keys [KeyHome,remaining,KeyJ])
    it "releases the original binding if a lock is cleared mid-press" $
      run config (tap KeyD <> nest KeyJ (tap KeyC) <> tap KeyJ) (keys [KeyLeft,KeyJ])
    it "allows a combo to toggle the current overlay" $
      run (config <> " (defcombo 500 (c k) (layer-lock))")
        (nest KeyA (nest KeyC (tap KeyK)) <> tap KeyJ <> nest KeyC (tap KeyK) <> tap KeyJ)
        (keys [KeyLeft,KeyJ])
    it "uses a locked derived layer for override scope" $
      run ("(deftri low high adjust) (defsrc a b c j k z)" <>
           "(deflayer base (layer-lock low) (layer-lock high) (layer-lock) bspc lsft z)" <>
           "(deflayer low _ _ _ _ _ _) (deflayer high _ _ _ _ _ _) (deflayer adjust _ _ _ _ _ _)" <>
           "(defoverride :layer adjust (shift bspc) del)")
        (keys [KeyA,KeyB,KeyC,KeyA,KeyB] <> nest KeyK (tap KeyJ) <> tap KeyC <> nest KeyK (tap KeyJ))
        (keys [KeyLeftShift,KeyDelete,KeyLeftShift] <> nest KeyLeftShift (tap KeyBackspace))
    it "can lock from a Leader action and keep the lock across a base switch" $
      run ("(defsrc a b c j z) (deflayer base (leader 500 (j) (layer-lock nav)) (layer-switch other) c j z)" <>
           "(deflayer other _ _ (layer-lock) right z) (deflayer nav _ _ _ left _)")
        (keys [KeyA,KeyJ,KeyB,KeyJ,KeyC,KeyJ]) (keys [KeyLeft,KeyRight])
    it "keeps a named lock through explicit add and remove" $
      run ("(defsrc a b c j z) (deflayer base (layer-add nav) (layer-rem nav) (layer-lock nav) j z)" <>
           "(deflayer nav _ _ _ left _)")
        (keys [KeyC,KeyA,KeyB,KeyJ,KeyB,KeyJ,KeyC,KeyJ]) (keys [KeyLeft,KeyLeft,KeyJ])
    it "tracks lock and ordinary activation independently over arbitrary sequences" $ property $ \flags ->
      let step (pinned,added,input,output) (lock,add) =
            let pinned' = if lock then not pinned else pinned
                added' = if lock then added else add
                key | lock = KeyC
                    | add = KeyA
                    | otherwise = KeyB
            in (pinned',added',input <> [key,KeyJ],output <> [if pinned' || added' then KeyLeft else KeyJ])
          (_,_,ins,outs) = foldl' step (False,False,[],[]) (take 25 flags)
      in run ("(defsrc a b c j z) (deflayer base (layer-add nav) (layer-rem nav) (layer-lock nav) j z)" <>
              "(deflayer nav _ _ _ left _)") (keys ins) (keys outs)

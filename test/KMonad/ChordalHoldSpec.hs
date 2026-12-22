module KMonad.ChordalHoldSpec (spec) where

import KMonad.App.Types (AppCfg(..))
import KMonad.Args.Joiner (joinConfigIO)
import KMonad.Args.Parser (parseTokens)
import KMonad.Args.Types
import KMonad.Keyboard
import KMonad.Prelude
import KMonad.Test.Config
import KMonad.Test.Input
import Test.Hspec
import Test.QuickCheck (property)

spec :: Spec
spec = do
  let hands = "(defhands (left a s d) (right j k l)) "
      base = hands <> "(defsrc a s j k spc z) (defalias act (chordal-hold 500 a lctl)) " <>
        "(deflayer base @act s (chordal-hold 500 j rsft) k spc z) "
      run text keys = checkApp text (map Right keys)
      roll a b = [mkPress a,mkPress b,mkRelease a,mkRelease b]
      nested a b = [mkPress a] <> tap b <> [mkRelease a]
      load text = runRIO (mempty :: LogFunc) $ do
        blocks <- either (throwString . show) pure (parseTokens text)
        joinConfigIO (cfg:blocks <> [KDefSrc (DefSrc Nothing [KEmit KeyA]),layer "base" KBlock])
  it "requires a hand assignment block and validates the optional timeout button" $ do
    build [layer "base" (KChordalHold 200 KBlock KBlock Nothing)]
      `shouldThrow` message "Missing at least 1 block of type: defhands"
    build [KDefHands [KeyA] [KeyJ],layer "base" (KChordalHold 200 KBlock KBlock (Just KTrans))]
      `shouldThrow` message "Encountered 'Transparent' outside of top-level layer"
  it "rejects duplicate blocks, empty hands and repeated positions" $ do
    load (hands <> hands) `shouldThrow` message "Encountered duplicate block of type: defhands"
    build [KDefHands [] [KeyJ],layer "base" KBlock]
      `shouldThrow` message "Invalid defhands: both hands need at least one key"
    forM_ ["(defhands (left a a) (right j))","(defhands (left a) (right j a))"] $ \text ->
      load text `shouldThrow` message "Invalid defhands: duplicate key KeyA"
  it "taps on an early release, and on same-hand rolls in either release order" $
    run base (tap KeyA <> roll KeyA KeyS <> nested KeyJ KeyK)
      (concatMap tap [KeyA,KeyA,KeyS,KeyJ,KeyK])
  it "uses both directions of opposite-hand chords" $
    run base (roll KeyA KeyK <> nested KeyJ KeyS)
      (roll KeyLeftCtrl KeyK <> nested KeyRightShift KeyS)
  it "uses normal hold behavior for neutral keys" $
    run base (nested KeyA KeySpace) (nested KeyLeftCtrl KeySpace)
  it "does not consider two unassigned positions to be on the same hand" $
    run ("(defhands (left s) (right j)) (defsrc a f z) (deflayer base (chordal-hold 500 a lctl) f z)")
      (nested KeyA KeyF) (nested KeyLeftCtrl KeyF)
  it "uses physical positions across layer changes, remaps and aliases" $
    run (hands <> "(defsrc a s j k z) (defalias act (chordal-hold 500 j lctl)) " <>
         "(deflayer base _ _ _ (layer-switch nav) z) (deflayer nav @act k s _ z)")
      (tap KeyK <> roll KeyA KeyS <> nested KeyA KeyJ)
      (tap KeyJ <> tap KeyK <> nested KeyLeftCtrl KeyS)
  it "allows a hold to select a layer before resolving the other key" $
    run (hands <> "(defsrc a j z) (deflayer base (chordal-hold 500 a (layer-toggle nav)) j z) " <>
         "(deflayer nav _ left _)")
      (nested KeyA KeyJ <> tap KeyJ) (tap KeyLeft <> tap KeyJ)
  it "uses the declared first combo member in either press order" $
    run (base <> "(defcombo 500 (s k) esc)")
      ([mkPress KeyA] <> roll KeyK KeyS <> [mkRelease KeyA,mkPress KeyJ] <> roll KeyS KeyK <> [mkRelease KeyJ])
      (tap KeyA <> tap KeyEsc <> nested KeyRightShift KeyEsc)
  it "supports fallthrough positions omitted from defsrc" $
    checkConfigured (\app -> app { _fallThrough = True }) 0 base
      (map Right (roll KeyA KeyD)) (tap KeyA <> tap KeyD)
  it "sends the timeout action without another input" $
    checkApp (hands <> "(defsrc a z) (deflayer base (chordal-hold 10 a lctl :timeout-button lalt) z)")
      [Right (mkPress KeyA),Left (mkPress KeyLeftAlt),Right (mkRelease KeyA)] (tap KeyLeftAlt)
  it "leaves tap-hold-next-press unchanged" $
    run (hands <> "(defsrc a s z) (deflayer base (tap-hold-next-press 500 a lctl) s z)")
      (nested KeyA KeyS) (nested KeyLeftCtrl KeyS)
  it "keeps the deciding press ahead of its release during buffered replay" $
    run (hands <> "(defsrc f a k z) (deflayer base (tap-hold 500 f lalt) (chordal-hold 500 a lctl) k z)")
      ([mkPress KeyF] <> nested KeyA KeyK <> [mkRelease KeyF])
      (tap KeyF <> nested KeyLeftCtrl KeyK)
  it "processes consecutive rolls without dropping or duplicating keys" $ property $ \flags ->
    let keys = take 12 (flags :: [Bool])
        other b = if b then KeyS else KeyK
        expected b = if b then tap KeyA <> tap KeyS else roll KeyLeftCtrl KeyK
    in run base (concatMap (roll KeyA . other) keys) (concatMap expected keys)

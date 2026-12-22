module KMonad.FlowTapSpec (spec) where

import KMonad.Keyboard
import KMonad.Prelude hiding (at)
import KMonad.Test.Input
import KMonad.App.Types (AppCfg(..))
import Test.Hspec
import Test.QuickCheck (property)

spec :: Spec
spec = do
  let dual = "(flow-tap 150 (tap-hold-next-press 500 a lctl))"
      base = "(defsrc a s j k z) (defalias act " <> dual <> ") (deflayer base @act s j k z)"
      nest k xs = [mkPress k] <> xs <> [mkRelease k]
      chord = nest KeyA (tap KeyJ)
      shortcut = nest KeyLeftCtrl (tap KeyJ)
      fast = tap KeyA <> tap KeyJ
      at t = map (Right . capturedAt t)
      run text keys = checkApp text (map Right keys)
  it "uses the original hold policy without a preceding stroke" $
    run base chord shortcut
  it "finishes the tap before the next input or the physical release" $
    checkApp base (map Right (tap KeyS <> [mkPress KeyA]) <>
      [Left (mkRelease KeyA),Right (mkRelease KeyA)]) (tap KeyS <> tap KeyA)
  it "compares press times strictly, ignoring releases" $
    forM_ [0,149,150,151] $ \dt ->
      checkApp base (at 100 [mkPress KeyS] <> at (100+dt) (mkRelease KeyS : chord))
        (tap KeyS <> if dt < 150 then fast else shortcut)
  it "renews the window with each immediate tap" $
    checkApp base (at 0 (tap KeyS) <> at 140 (tap KeyA) <> at 280 chord)
      (tap KeyS <> tap KeyA <> fast)
  it "does not turn a shortcut into typing" $
    run base (chord <> chord) (shortcut <> shortcut)
  it "breaks the run on an explicit raw press" $
    run ("(defsrc a s j k z) (deflayer base " <> dual <>
         " (press-only x) j (release-only x) z)")
      (tap KeyJ <> tap KeyS <> tap KeyK <> chord)
      (tap KeyJ <> tap KeyX <> shortcut)
  it "preserves Repeat history but starts a fresh decision after repeating" $
    run ("(defsrc a s j k z) (deflayer base " <> dual <> " s j (repeat-key) z)")
      (tap KeyS <> tap KeyA <> tap KeyK <> chord)
      (tap KeyS <> tap KeyA <> tap KeyA <> shortcut)
  it "accepts synthetic capitalization and capitalizes the immediate tap" $
    run ("(defsrc a s j k z) (deflayer base " <> dual <> " s j (caps-word) z)")
      (tap KeyK <> tap KeyS <> chord <> tap KeyK)
      (concatMap (nest KeyLeftShift . tap) [KeyS,KeyA,KeyJ])
  it "disables the shortcut at zero even for simultaneous presses" $
    checkApp "(defsrc a s j z) (deflayer base (flow-tap 0 (tap-next-press a lctl)) s j z)"
      (at 10 (tap KeyS <> chord)) (tap KeyS <> shortcut)
  it "classifies mapped letters, punctuation and navigation" $
    forM_ [("spc",KeySpace,True),("apos",KeyApostrophe,True),("left",KeyLeft,False),
           ("1",Key1,False),("esc",KeyEsc,False)] $ \(name,k,text) ->
      run ("(defsrc a s j z) (deflayer base " <> dual <> " " <> name <> " j z)")
        (tap KeyJ <> tap KeyS <> chord) (tap KeyJ <> tap k <> if text then fast else shortcut)
  it "accepts Shift but lets Ctrl interrupt a typing run" $
    forM_ [("lsft",KeyLeftShift,fast),("rctl",KeyRightCtrl,shortcut)] $ \(name,k,result) ->
      run ("(defsrc a s j z) (deflayer base " <> dual <> " " <> name <> " j z)")
        (tap KeyJ <> nest KeyS chord) (tap KeyJ <> nest k result)
  it "precedes Chordal Hold even on an opposite-hand press" $
    run "(defhands (left a s) (right j)) (defsrc a s j z) (deflayer base (flow-tap 150 (chordal-hold 500 a lctl)) s j z)"
      (chord <> tap KeyS <> chord) (shortcut <> tap KeyS <> fast)
  it "handles fallthrough typing" $
    checkConfigured (\app -> app { _fallThrough = True }) 0 base
      (map Right (tap KeyX <> chord)) (tap KeyX <> fast)
  it "uses the original capture time of a deferred tap" $
    checkApp ("(defsrc a s j z) (deflayer base " <> dual <> " (tap-hold 500 s lalt) j z)")
      (at 1 [mkPress KeyS] <> at 200 chord <> at 210 [mkRelease KeyS])
      (tap KeyS <> shortcut)
  it "detects a wrapper used only in a combo" $
    run ("(defsrc a s j k z) (deflayer base a s j k z) (defcombo 500 (a k) " <> dual <> ")")
      (tap KeyS <> nest KeyA (nest KeyK (tap KeyJ))) (tap KeyS <> fast)
  it "uses the resolved override target" $
    run ("(defsrc a s j k z) (deflayer base " <> dual <> " s j lsft z) (defoverride (shift s) del)")
      (nest KeyK (tap KeyS) <> chord)
      (tap KeyLeftShift <> tap KeyDelete <> tap KeyLeftShift <> shortcut)
  it "handles arbitrary gaps at a fixed capture origin" $ property $ \n ->
    let gap = n `mod` 300
    in checkApp base (at 500 (tap KeyS) <> at (500+gap) chord)
         (tap KeyS <> if gap < 150 then fast else shortcut)

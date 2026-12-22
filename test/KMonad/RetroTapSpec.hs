module KMonad.RetroTapSpec (spec) where

import KMonad.Keyboard
import KMonad.Prelude
import KMonad.Test.Input
import Test.Hspec

spec :: Spec
spec = do
  let base = "(defsrc a j k z) (deflayer base (retro-tap 10 x lctl) j k z)"
      fast = "(defsrc a j k z) (deflayer base (retro-tap 500 x lctl) j k z)"
      ctrl = KeyLeftCtrl
      start = [Right (mkPress KeyA),Left (mkPress ctrl)]
      finish = [Right (mkRelease KeyA)]
      nest k xs = [mkPress k] <> xs <> [mkRelease k]
      late = tap ctrl <> tap KeyX
  it "sends only the tap on early release" $
    checkApp fast (map Right (tap KeyA)) (tap KeyX)
  it "releases the timed modifier before tapping on an uninterrupted release" $
    checkApp base (start <> finish) late
  it "uses a hold without tapping when interrupted before the timeout" $
    checkApp fast (map Right (nest KeyA (tap KeyJ))) (nest ctrl (tap KeyJ))
  it "cancels the late tap on a press after the timeout in both release orders" $ do
    checkApp base (start <> map Right (tap KeyJ) <> finish) (nest ctrl (tap KeyJ))
    checkApp base (start <> [Right (mkPress KeyJ)] <> finish <> [Right (mkRelease KeyJ)])
      [mkPress ctrl,mkPress KeyJ,mkRelease ctrl,mkRelease KeyJ]
  it "ignores releases of keys held before the decision" $
    checkApp base ([Right (mkPress KeyK)] <> start <> [Right (mkRelease KeyK)] <> finish)
      ([mkPress KeyK,mkPress ctrl,mkRelease KeyK,mkRelease ctrl] <> tap KeyX)
  it "counts a blocked key as an interruption" $
    checkApp "(defsrc a j z) (deflayer base (retro-tap 10 x lctl) XX z)"
      (start <> map Right (tap KeyJ) <> finish) (tap ctrl)
  it "activates a layer before the interrupt and restores it on release" $
    checkApp "(defsrc a j z) (deflayer base (retro-tap 500 x (layer-toggle nav)) j z) (deflayer nav _ left _)"
      (map Right (nest KeyA (tap KeyJ) <> tap KeyJ)) (tap KeyLeft <> tap KeyJ)
  it "repeats the late tap without the released modifier" $
    checkApp "(defsrc a j z) (deflayer base (retro-tap 10 x lctl) (repeat-key) z)"
      (start <> finish <> map Right (tap KeyJ)) (late <> tap KeyX)
  it "does not match a modifier override after a late release" $
    checkApp (base <> "(defoverride (ctrl x) del)") (start <> finish) late
  it "matches a virtual release and does not count the other member's release as a press" $
    checkApp "(defsrc a j z) (deflayer base a j z) (defcombo 500 (a j) (retro-tap 10 x lctl))"
      ([Right (mkPress KeyJ)] <> start <> finish <> [Right (mkRelease KeyJ)]) late

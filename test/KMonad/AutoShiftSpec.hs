module KMonad.AutoShiftSpec (spec) where

import KMonad.Args.Types
import KMonad.Keyboard
import KMonad.Prelude hiding (wait)
import KMonad.Test.Config
import KMonad.Test.Input
import Test.Hspec
import Test.QuickCheck (property)

spec :: Spec
spec = do
  let shift = KeyLeftShift
      shifted k = [mkPress shift] <> tap k <> [mkRelease shift]
      base = "(defsrc a b j z) (defalias ax (auto-shift 500 x)) (deflayer base @ax (auto-shift 500 1) j z)"
      timed = "(defsrc a b j z) (deflayer base (auto-shift 10 x) b j z)"
      wait = [Right (mkPress KeyA),Left (mkPress KeyX)]
      held = wait <> [Right (mkRelease KeyA)]
      run text keys = checkApp text (map Right keys)
  it "rejects zero and modifier targets" $
    forM_ [KAutoShift 0 KeyX,KAutoShift 100 shift] $ \b ->
      build [layer "base" b] `shouldThrow`
        message "auto-shift requires a positive timeout and a non-modifier key"
  it "taps letters and digits on early release" $
    run base (tap KeyA <> tap KeyB) (tap KeyX <> tap Key1)
  it "presses Shift and the target on timeout without further input" $
    checkApp timed held (shifted KeyX)
  it "drops Shift before another key while preserving the held target" $
    checkApp timed (wait <> map Right (tap KeyJ <> [mkRelease KeyA]))
      ([mkPress shift,mkPress KeyX,mkRelease shift] <> tap KeyJ <> [mkRelease KeyX])
  it "keeps a physical Shift pressed during the shifted hold" $
    checkApp "(defsrc a j z) (deflayer base (auto-shift 10 x) lsft z)"
      (wait <> map Right [mkPress KeyJ,mkRelease KeyA,mkRelease KeyJ])
      [mkPress shift,mkPress KeyX,mkRelease shift,mkPress shift,mkRelease KeyX,mkRelease shift]
  it "keeps the original target when a layer ends during the hold" $
    checkApp "(defsrc a j z) (deflayer base a (layer-toggle nav) z) (deflayer nav (auto-shift 10 x) _ _)"
      ([Right (mkPress KeyJ)] <> wait <> map Right [mkRelease KeyJ,mkRelease KeyA] <> map Right (tap KeyA))
      (shifted KeyX <> tap KeyA)
  it "commits rolls in press order for either release order" $ property $ \flags ->
    let cases = take 20 (flags :: [Bool])
        roll b = [mkPress KeyA,mkPress KeyB] <> map mkRelease
          (if b then [KeyB,KeyA] else [KeyA,KeyB])
    in run base (concatMap roll cases) (concatMap (const (tap KeyX <> tap Key1)) cases)
  it "bypasses the timer with either Shift, Ctrl, Alt or Meta already held" $
    forM_ [("lsft",shift),("rsft",KeyRightShift),("lctl",KeyLeftCtrl),
           ("ralt",KeyRightAlt),("lmet",KeyLeftMeta)] $ \(name,k) ->
      checkApp ("(defsrc a j z) (deflayer base (auto-shift 500 x) " <> name <> " z)")
        ([Right (mkPress KeyJ)] <> wait <> map Right [mkRelease KeyJ,mkRelease KeyA])
        [mkPress k,mkPress KeyX,mkRelease k,mkRelease KeyX]
  it "remembers the shifted shortcut for Repeat" $
    checkApp "(defsrc a j z) (deflayer base (auto-shift 10 x) (repeat-key) z)"
      (held <> map Right (tap KeyJ)) (shifted KeyX <> shifted KeyX)
  it "lets Flow Tap settle the key immediately" $
    checkApp "(defsrc a j z) (deflayer base (flow-tap 150 (auto-shift 500 x)) j z)"
      (map Right (tap KeyJ <> [mkPress KeyA]) <> [Left (mkRelease KeyX),Right (mkRelease KeyA)])
      (tap KeyJ <> tap KeyX)
  it "shares Shift with Caps Word and releases it once" $
    checkApp "(defsrc a j z) (deflayer base (auto-shift 10 x) (caps-word) z)"
      (map Right (tap KeyJ) <> held <> map Right (tap KeyJ)) (shifted KeyX)
  it "resolves shifted key overrides on timeout" $
    checkApp (timed <> "(defoverride (shift x) del)")
      [Right (mkPress KeyA),Left (mkPress KeyDelete),Right (mkRelease KeyA)]
      (tap shift <> tap KeyDelete <> tap shift)
  it "uses the virtual combo release" $
    checkApp "(defsrc a b z) (deflayer base a b z) (defcombo 500 (a b) (auto-shift 10 x))"
      [Right (mkPress KeyB),Right (mkPress KeyA),Left (mkPress KeyX),
       Right (mkRelease KeyA),Right (mkRelease KeyB)] (shifted KeyX)

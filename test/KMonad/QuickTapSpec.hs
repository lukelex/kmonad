module KMonad.QuickTapSpec (spec) where

import KMonad.Keyboard
import KMonad.Prelude hiding (repeated)
import KMonad.Test.Input
import Test.Hspec
import Test.QuickCheck (property)

spec :: Spec
spec = do
  let binding = "(quick-tap 150 500 bspc lctl)"
      base = "(defsrc a b j z) (defalias qt " <> binding <> ") (deflayer base @qt @qt j z)"
      run text keys = checkApp text (map Right keys)
      timed t = map (Right . capturedAt t)
      chord k = [mkPress k] <> tap KeyJ <> [mkRelease k]
      back = tap KeyBackspace
      shortcut = chord KeyLeftCtrl
      repeated = chord KeyBackspace
      gapTest dt = checkApp base (timed 100 (tap KeyA) <> timed (100+dt) (chord KeyA))
        (back <> if dt < 150 then repeated else shortcut)
  it "taps the entire literal using host layout overrides before release" $
    run "(defsrc a j z) (deflayer base (text \"z Z\" :layout ((\"z\" y) (\"Z\" S-y))) j z)"
      (chord KeyA) (tap KeyY <> tap KeySpace <> [mkPress KeyLeftShift] <> tap KeyY <> [mkRelease KeyLeftShift] <> tap KeyJ)
  it "adjusts future holds and restores configured times" $
    checkApp "(defsrc a b j z) (deflayer base (tapping-term-dec 499) (tapping-term-reset) (tap-hold 500 x lctl) z)"
      (map Right (tap KeyA <> [mkPress KeyJ]) <> [Left (mkPress KeyLeftCtrl)] <>
       map Right ([mkRelease KeyJ] <> tap KeyB <> tap KeyJ)) (tap KeyLeftCtrl <> tap KeyX)
  it "locks the next binding across unrelated keys" $
    run "(defsrc a b j z) (deflayer base (key-lock) lctl j z)"
      (tap KeyA <> tap KeyB <> tap KeyJ <> tap KeyB) shortcut
  it "holds a layer and toggles its lock by tap count" $
    run "(defsrc a j z) (deflayer base (layer-tap-toggle nav 2) j z) (deflayer nav _ x _)"
      (chord KeyA <> tap KeyJ <> concat (replicate 2 (tap KeyA <> tap KeyA <> tap KeyJ)))
      (tap KeyX <> tap KeyJ <> tap KeyX <> tap KeyJ)
  it "releases a mirrored binding after the mirror and layer are lifted" $
    run "(defsrc a b j k z) (deflayer base (swap-hands (j k)) (layer-toggle nav) j k z) (deflayer nav _ _ x y _)"
      ([mkPress KeyB,mkPress KeyA,mkPress KeyJ,mkRelease KeyA,mkRelease KeyB,mkRelease KeyJ] <> tap KeyJ)
      (tap KeyY <> tap KeyJ)
  describe "tap dance" $ do
    let dance = run "(defsrc a j z) (deflayer base (tap-dance 200 :tap x :hold lctl :double-tap y :double-hold lsft) j z)"
    it "settles a single tap before the next key" $ dance (tap KeyA <> tap KeyJ) (tap KeyX <> tap KeyJ)
    it "holds on interruption" $ dance (chord KeyA) shortcut
    it "distinguishes double taps" $ dance (tap KeyA <> tap KeyA) (tap KeyY)
    it "holds the second press" $ dance (tap KeyA <> chord KeyA) (chord KeyLeftShift)
  it "holds the repeat target through another key until release" $
    run base (tap KeyA <> chord KeyA) (back <> repeated)
  it "disables repeats at zero" $
    checkApp "(defsrc a j z) (deflayer base (quick-tap 0 500 bspc lctl) j z)"
      (timed 10 (tap KeyA <> chord KeyA)) (back <> shortcut)
  it "uses the strict press-to-press boundary" $
    mapM_ gapTest [0,149,150,151]
  it "checks arbitrary gaps" $ property $ \dt -> gapTest (dt `mod` 300)
  it "does not extend the window to the release time" $
    checkApp base (timed 0 [mkPress KeyA] <> timed 149 [mkRelease KeyA] <> timed 151 (chord KeyA))
      (back <> shortcut)
  it "renews the window on a third quick press" $
    checkApp base (timed 0 (tap KeyA) <> timed 140 (tap KeyA) <> timed 280 (chord KeyA))
      (back <> back <> repeated)
  it "resets on an intervening press, including an unmapped key" $
    run base (tap KeyA <> tap KeyX <> chord KeyA) (back <> shortcut)
  it "does not share history between positions using one alias" $
    run base (tap KeyA <> chord KeyB) (back <> shortcut)
  it "distinguishes layers even without an intervening press" $
    run ("(defsrc a b j z) (defalias qt " <> binding <> ") (deflayer base @qt (layer-toggle nav) j z) " <>
         "(deflayer nav @qt _ _ _)")
      ([mkPress KeyB] <> tap KeyA <> [mkRelease KeyB] <> chord KeyA) (back <> shortcut)
  it "does not arm after a timeout hold" $
    checkApp "(defsrc a j z) (deflayer base (quick-tap 500 10 bspc lctl :timeout-button lalt) j z)"
      ([Right (mkPress KeyA),Left (mkPress KeyLeftAlt),Right (mkRelease KeyA)] <> map Right (chord KeyA))
      (tap KeyLeftAlt <> shortcut)
  it "supports virtual bindings in either combo order" $
    run ("(defsrc a b j z) (deflayer base a b j z) (defcombo 500 (a b) " <> binding <> ")")
      ([mkPress KeyA,mkPress KeyB,mkRelease KeyA,mkRelease KeyB,mkPress KeyB,mkPress KeyA] <>
       tap KeyJ <> [mkRelease KeyB,mkRelease KeyA]) (back <> repeated)

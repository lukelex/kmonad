module KMonad.OverrideSpec (spec) where

import KMonad.Keyboard
import KMonad.Model.Override
import KMonad.Prelude
import KMonad.Test.Input (tap)
import Test.Hspec hiding (around)

run :: [Rule] -> [KeyEvent] -> [KeyEvent]
run rs = go (either (error . unpack) id (compile rs))
  where
    go _ [] = []
    go state (e:es) =
      let (next,out) = apply "base" (set switch Press e) e state
      in out <> go next es

spec :: Spec
spec = do
  let shift = KeyLeftShift
      ctrl = KeyLeftCtrl
      back = KeyBackspace
      del = KeyDelete
      rule = Rule Nothing [Shift] back [] del
      around k xs = [mkPress k] <> xs <> [mkRelease k]
  it "masks either Shift, then restores it after the replacement" $
    forM_ [shift,KeyRightShift] $ \s ->
      run [rule] (around s (tap back)) `shouldBe` tap s <> tap del <> tap s
  it "never resurrects a modifier released before the replacement" $
    run [rule] [mkPress shift,mkPress back,mkRelease shift,mkRelease back]
      `shouldBe` tap shift <> tap del
  it "preserves unrelated modifiers" $
    run [rule] (around ctrl (around shift (tap back)))
      `shouldBe` around ctrl (tap shift <> tap del <> tap shift)
  it "restores Shift for overlapping typing and masks it again when needed" $
    run [rule] (around shift (around back (tap KeyA)))
      `shouldBe` tap shift <> around del (around shift (tap KeyA)) <> tap shift
  it "prefers a more specific match and does not chain replacements" $
    run [rule,Rule Nothing [Shift,Ctrl] back [KeyLeftAlt] KeyX,Rule Nothing [Alt] KeyX [] KeyY]
      (around ctrl (around shift (tap back))) `shouldBe`
        around ctrl (tap shift) <> around KeyLeftAlt (tap KeyX) <> around ctrl (tap shift)
  it "distinguishes physical sides and layer scopes" $
    run [rule,Rule (Just "base") [Exact shift] back [] KeyX,Rule (Just "nav") [Shift] back [] KeyY]
      (around shift (tap back) <> around KeyRightShift (tap back)) `shouldBe`
        tap shift <> tap KeyX <> tap shift <> tap KeyRightShift <> tap del <> tap KeyRightShift
  it "shares a replacement with a physical key already held" $
    run [rule] (around del (around shift (tap back))) `shouldBe`
      around del (tap shift <> tap shift)
  it "rejects duplicate triggers, ambiguous groups and invalid keys" $
    forM_ [[rule,rule],[Rule Nothing [Shift, Exact shift] back [] del],
           [Rule Nothing [] back [] del],[Rule Nothing [Shift] ctrl [] del],
           [Rule Nothing [Shift] back [KeyA] del]] $ \rules ->
      isLeft (compile rules) `shouldBe` True

module KMonad.OverrideSpec (spec) where

import KMonad.Keyboard
import KMonad.Model.Override
import KMonad.Prelude
import KMonad.Test.Input (tap, checkApp, checkConfigured)
import KMonad.App.Types (AppCfg(..))
import KMonad.Args.Joiner (joinConfigIO)
import KMonad.Args.Parser (parseTokens)
import KMonad.Test.Config (cfg, message)
import Test.Hspec hiding (around)
import Test.QuickCheck (property,shuffle,forAll)
import qualified RIO.Set as S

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
  it "swaps modifiers until toggled back and preserves held releases" $
    checkApp "(defsrc a b c z) (deflayer base (magic-swap lctl lsft) lctl lsft z)"
      (map Right (tap KeyA <> around KeyB (tap KeyA) <> tap KeyC <> tap KeyA <> tap KeyB))
      (tap shift <> tap ctrl <> tap ctrl)
  it "matches overrides against swapped modifiers" $
    checkApp ("(defsrc a b c z) (deflayer base (magic-swap lctl lsft) lctl bspc z) " <>
              "(defoverride (shift bspc) del)")
      (map Right (tap KeyA <> around KeyB (tap KeyC)))
      (tap shift <> tap del <> tap shift)
  it "rejects invalid swap pairs" $
    forM_ ["lctl a","lsft lsft"] $ \pair ->
      parseTokens ("(defalias x (magic-swap " <> pair <> "))") `shouldSatisfy` isLeft
  it "masks either Shift, then restores it after the replacement" $
    forM_ [shift,KeyRightShift] $ \s ->
      run [rule] (around s (tap back)) `shouldBe` tap s <> tap del <> tap s
  it "never resurrects a modifier released before the replacement" $
    run [rule] [mkPress shift,mkPress back,mkRelease shift,mkRelease back]
      `shouldBe` tap shift <> tap del
  it "preserves unrelated modifiers" $
    run [rule] (around ctrl (around shift (tap back)))
      `shouldBe` around ctrl (tap shift <> tap del <> tap shift)
  it "accepts either Meta key and forwards releases from before startup" $
    forM_ [KeyLeftMeta,KeyRightMeta] $ \m ->
      run [Rule Nothing [Meta] KeyA [] KeyB] (mkRelease KeyX : around m (tap KeyA))
        `shouldBe` [mkRelease KeyX] <> tap m <> tap KeyB <> tap m
  it "forwards an explicit release unless it would drop a replacement modifier" $ do
    let plan = either (error . unpack) id (compile [Rule Nothing [Shift] KeyA [ctrl] KeyB])
        release = mkRelease ctrl
        (s,_) = apply "base" (mkPress shift) (mkPress shift) plan
        (held,_) = apply "base" (mkPress KeyA) (mkPress KeyA) s
    snd (applyRaw "base" release release plan) `shouldBe` [release]
    snd (applyRaw "base" release release held) `shouldBe` []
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
  it "balances every output across arbitrary press and release orders" $ property $
    let keys = [shift,KeyRightShift,ctrl,back,del,KeyX,KeyY]
        rules = [rule,Rule Nothing [Ctrl] KeyX [shift] KeyY]
        step down e
          | isPress e && S.notMember k down = Just (S.insert k down)
          | isRelease e && S.member k down = Just (S.delete k down)
          | otherwise = Nothing
          where k = e^.keycode
    in forAll (shuffle keys) $ \presses -> forAll (shuffle keys) $ \releases ->
      foldM step S.empty (run rules (map mkPress presses <> map mkRelease releases)) == Just S.empty
  it "rejects duplicate triggers, ambiguous groups and invalid keys" $
    forM_ [[rule,rule],[Rule Nothing [Shift, Exact shift] back [] del],
           [Rule Nothing [] back [] del],[Rule Nothing [Shift] ctrl [] del],
           [Rule Nothing [Shift] back [KeyA] del]] $ \rules ->
      isLeft (compile rules) `shouldBe` True
  describe "defoverride" $ do
    let global = "(defoverride (shift bspc) del)"
        live text keys = checkApp text (map Right keys)
        load text = runRIO (mempty :: LogFunc) $ do
          blocks <- either (throwString . show) pure $
            parseTokens ("(defsrc a) (deflayer base a)" <> text)
          joinConfigIO (cfg:blocks)
    it "rejects unknown scopes and duplicated rules across blocks" $ do
      load "(defoverride :layer missing (shift a) b)"
        `shouldThrow` message "Reference to non-existent layer: missing"
      load (global <> global) `shouldThrow` message "Invalid defoverride: duplicate trigger"
      load "(defoverride (shift lsft a) b)"
        `shouldThrow` message "Invalid defoverride: duplicate or overlapping modifiers"
      load "(defoverride (ctrl a) lsft)"
        `shouldThrow` message "Invalid defoverride: trigger and replacement must be non-modifier keys"
    it "keeps a scoped replacement when the layer ends first" $
      live ("(defsrc a b c z) (deflayer base (layer-toggle nav) lsft bspc z) " <>
            "(deflayer nav _ _ _ _) (defoverride :layer nav (shift bspc) del)")
        ([mkPress KeyA,mkPress KeyB,mkPress KeyC,mkRelease KeyA,mkRelease KeyB,mkRelease KeyC]
         <> around KeyB (tap KeyC))
        (tap shift <> tap del <> around shift (tap back))
    it "remembers the replacement shortcut and does not match it again" $
      live ("(defsrc a b z) (deflayer base S-bspc (repeat-key) z) " <>
            "(defoverride (shift bspc) (lctl x) (ctrl x) y)")
        (tap KeyA <> tap KeyB)
        (tap shift <> around ctrl (tap KeyX) <> tap shift <> around ctrl (tap KeyX))
    it "runs before Caps Word and ignores Shift generated by capitalization" $
      live ("(defsrc a b c z) (deflayer base (caps-word) x y z) " <>
            "(defoverride (shift y) del)")
        (tap KeyA <> around KeyB (tap KeyC) <> tap KeyA)
        (around shift (around KeyX (tap KeyY)))
    it "handles a combo target while the modifier is released first" $
      live ("(defsrc a j k z) (deflayer base rsft j k z) (defcombo 500 (j k) bspc)" <> global)
        [mkPress KeyA,mkPress KeyK,mkPress KeyJ,mkRelease KeyA,mkRelease KeyK,mkRelease KeyJ]
        (tap KeyRightShift <> tap del)
    it "matches fallthrough with explicit press-only and release-only modifiers" $
      checkConfigured (\app -> app { _fallThrough = True }) 0
        ("(defsrc a b z) (deflayer base (press-only lsft) (release-only lsft) z)" <> global)
        (map Right (tap KeyA <> tap KeyA <> tap back <> tap KeyB <> tap back))
        (tap shift <> tap del <> tap shift <> tap back)
    it "matches both sides of modifier groups but preserves a newly held replacement modifier" $
      live "(defsrc a b c z) (deflayer base ralt x lctl z) (defoverride (alt x) (lctl y))"
        [mkPress KeyA,mkPress KeyB,mkPress KeyC,mkRelease KeyA,mkRelease KeyB,mkRelease KeyC]
        (tap KeyRightAlt <> around ctrl (tap KeyY))
    it "pairs identical resolved sources from separate bindings across a layer change" $
      live ("(defsrc a b c d z) (deflayer base lsft bspc bspc (layer-toggle nav) z) " <>
            "(deflayer nav _ _ _ _ _) (defoverride :layer nav (shift bspc) home)" <> global)
        (around KeyA [mkPress KeyB,mkPress KeyD,mkPress KeyC,mkRelease KeyB,mkRelease KeyD,mkRelease KeyC])
        (tap shift <> [mkPress del,mkPress KeyHome,mkRelease del,mkRelease KeyHome] <> tap shift)
    it "matches tap-hold output in a macro and restores the modifier for the next key" $
      live ("(defsrc a b z) (deflayer base lsft (tap-hold 500 (tap-macro bspc x) lalt) z)" <> global)
        (around KeyA (tap KeyB)) (tap shift <> tap del <> around shift (tap KeyX))

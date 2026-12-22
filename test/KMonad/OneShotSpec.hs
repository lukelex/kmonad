module KMonad.OneShotSpec (spec) where

import KMonad.Keyboard
import KMonad.App.Types (AppCfg(..))
import KMonad.Args.Types
import KMonad.Args.Parser (parseTokens)
import KMonad.Prelude hiding (use)
import qualified KMonad.Model.OneShot as S
import KMonad.Test.Config
import KMonad.Test.Input
import Test.Hspec hiding (pending)
import Test.QuickCheck (property)

spec :: Spec
spec = do
  let shift = S.Mod KeyLeftShift
      nav = S.Layer "nav"
      down t = S.update 0 (S.Down t)
      up t = S.update 10 (S.Up t 100)
      arm t = up t . down t
      pending = arm shift S.initial
      use t = snd . S.commit t
  it "starts the timeout at release and expires at the exact deadline" $ do
    S.timed pending `shouldBe` True
    use 109 pending `shouldBe` [KeyLeftShift]
    use 110 pending `shouldBe` []
    use 110 (S.update 110 (S.Down shift) pending) `shouldBe` [KeyLeftShift]
  it "consumes stacked targets together and leaves a held layer active" $ do
    let state = down nav (arm (S.Mod KeyLeftCtrl) pending)
        (next,mods) = S.commit 12 state
    mods `shouldBe` [KeyLeftShift,KeyLeftCtrl]
    S.layers next `shouldBe` ["nav"]
    S.layers (up nav next) `shouldBe` []
    use 13 next `shouldBe` []
  it "counts overlapping bindings for the same target" $ do
    let state = up shift (down shift (down shift S.initial))
        (next,_) = S.commit 12 state
    use 500 next `shouldBe` [KeyLeftShift]
    use 500 (up shift next) `shouldBe` []
  it "locks on a double tap, unlocks on the third, and ignores stale releases" $ do
    let locked = arm shift pending
    S.timed locked `shouldBe` False
    use 500 (fst (S.commit 200 locked)) `shouldBe` [KeyLeftShift]
    use 12 (arm shift locked) `shouldBe` []
    use 12 (up shift (S.update 10 S.Cancel locked)) `shouldBe` []
  it "supports independent deadlines and zero for no expiry" $ do
    let state = S.update 20 (S.Up nav 0) (down nav pending)
    S.layers (S.expire 500 state) `shouldBe` ["nav"]
    use 500 state `shouldBe` []
  describe "live one-shots" $ do
    let base = "(defsrc a s d f g h j k z) " <>
          "(defalias os (one-shot-mod lsft) nav (one-shot-layer nav)) " <>
          "(deflayer base @os (one-shot-mod lctl) @nav (one-shot-cancel) XX lsft j k z) " <>
          "(deflayer nav _ _ _ _ _ _ left right _)"
        run text events = checkApp text (map Right events)
        keys = concatMap tap
        nest k xs = [mkPress k] <> xs <> [mkRelease k]
        shifted k = nest KeyLeftShift (tap k)
    it "validates modifier targets, layer names and timeout bounds" $ do
      build [layer "base" (KOneShotMod KeyA 100)] `shouldThrow` message "one-shot-mod requires a modifier key"
      build [layer "base" (KOneShotLayer "missing" 100)] `shouldThrow` message "Reference to non-existent layer: missing"
      forM_ ["-1","60001","18446744073709551616"] $ \ms ->
        isLeft (parseTokens ("(defalias x (one-shot-mod lsft :timeout " <> ms <> "))")) `shouldBe` True
    it "does not emit an unused modifier" $
      run base (keys [KeyA,KeyF,KeyJ]) (tap KeyJ)
    it "stacks modifiers and layers across blocked keys and consumes them once" $
      run base (keys [KeyS,KeyD,KeyA,KeyG,KeyJ,KeyK])
        (nest KeyLeftCtrl (shifted KeyLeft) <> tap KeyK)
    it "waits through modifier-only actions and shares physical ownership" $ do
      run base (keys [KeyA,KeyH,KeyJ]) (tap KeyLeftShift <> shifted KeyJ)
      run base (tap KeyA <> nest KeyH (keys [KeyJ,KeyK])) (nest KeyLeftShift (keys [KeyJ,KeyK]))
    it "does not modify a second overlapping press" $
      run base (tap KeyA <> [mkPress KeyJ,mkPress KeyK,mkRelease KeyJ,mkRelease KeyK])
        [mkPress KeyLeftShift,mkPress KeyJ,mkRelease KeyLeftShift,mkPress KeyK,mkRelease KeyJ,mkRelease KeyK]
    it "covers multiple strokes during a hold without arming on release" $
      run base (nest KeyA (nest KeyD (keys [KeyJ,KeyK])) <> tap KeyJ)
        (shifted KeyLeft <> shifted KeyRight <> tap KeyJ)
    it "locks both kinds on double tap and clears each on the third tap" $
      run base (keys [KeyA,KeyA,KeyD,KeyD,KeyJ,KeyK,KeyA,KeyJ,KeyD,KeyK])
        (shifted KeyLeft <> shifted KeyRight <> tap KeyLeft <> tap KeyK)
    it "cancels locked and pending targets together" $
      run base (keys [KeyA,KeyA,KeyD,KeyF,KeyJ]) (tap KeyJ)
    it "expires before lookup after an idle interval" $
      run ("(defsrc a d j k z) (deflayer base (one-shot-mod lsft :timeout 5) " <>
           "(one-shot-layer nav :timeout 5) j (pause 25) z) (deflayer nav _ _ left _ _)")
        (keys [KeyA,KeyD,KeyK,KeyJ]) (tap KeyJ)
    it "resolves overrides with both the pending modifier and the pending layer" $
      run (base <> " (defoverride :layer nav (shift left) home)") (keys [KeyD,KeyA,KeyJ,KeyJ])
        (tap KeyHome <> tap KeyJ)
    it "leaves independently locked layers active after consumption" $
      run ("(defsrc a d j z) (deflayer base (layer-lock nav) (one-shot-layer nav) j z)" <>
           "(deflayer nav _ _ left _)") (keys [KeyA,KeyD,KeyJ,KeyJ,KeyA,KeyJ])
        (keys [KeyLeft,KeyLeft,KeyJ])
    it "uses pending layers for combos and preserves the virtual release" $
      run (base <> " (defcombo 500 :layer nav (j k) esc)")
        (keys [KeyA,KeyD] <> nest KeyJ (tap KeyK) <> tap KeyJ) (shifted KeyEsc <> tap KeyJ)
    it "supports fallthrough as the consuming stroke" $
      checkConfigured (\app -> app { _fallThrough = True }) 0 base
        (map Right (keys [KeyA,KeyX,KeyJ])) (shifted KeyX <> tap KeyJ)
    it "ignores Repeat as a consumer and remembers the modified stroke" $
      run "(defsrc a j k z) (deflayer base (one-shot-mod lsft) j (repeat-key) z)"
        (keys [KeyJ,KeyA,KeyK,KeyJ,KeyK]) (tap KeyJ <> tap KeyJ <> shifted KeyJ <> shifted KeyJ)
    it "consumes only the first emitted key of a macro" $
      run "(defsrc a j z) (deflayer base (one-shot-mod lsft) (tap-macro x y) z)"
        (keys [KeyA,KeyJ]) (shifted KeyX <> tap KeyY)
    it "preserves a pending modifier until a tap-hold commits" $
      run "(defsrc a j z) (deflayer base (one-shot-mod lsft) (tap-hold 500 x lctl) z)"
        (keys [KeyA,KeyJ]) (shifted KeyX)
    it "shares Shift with Caps Word" $
      run "(defsrc a j k z) (deflayer base (one-shot-mod lsft) j (caps-word) z)"
        (keys [KeyK,KeyA,KeyJ,KeyK,KeyJ]) (shifted KeyJ <> tap KeyJ)
    it "balances arbitrary runs of taps and cancellations" $ property $ \flags ->
      let cases = take 18 (flags :: [Bool])
          input b = keys (if b then [KeyA,KeyJ] else [KeyA,KeyF,KeyK])
          output b = if b then shifted KeyJ else tap KeyK
      in run base (concatMap input cases) (concatMap output cases)

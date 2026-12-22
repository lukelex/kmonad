module KMonad.OutputSpec (spec) where

import KMonad.Keyboard
import KMonad.App.Types (AppCfg(..))
import KMonad.Test.Input
import KMonad.Model.Output
import KMonad.Prelude
import qualified RIO.Map as M
import Test.Hspec

events :: [Intent] -> [KeyEvent]
events = go emptyOutput
  where
    go _ [] = []
    go state (i:rest) = let (next,out) = resolve i state in out <> go next rest

spec :: Spec
spec = do
  let a = mkPress KeyA
      b = mkPress KeyB
      normal = map Stroke . tap
      again = [Begin a Same,End a]
      alt = [Begin b (Alternate M.empty),End b]
      ctrl = KeyLeftCtrl
      shortcut k = [mkPress ctrl] <> tap k <> [mkRelease ctrl]
  it "ignores empty history, raw keys and modifiers" $
    events (map Raw (tap KeyX) <> normal ctrl <> again <> alt) `shouldBe` tap KeyX <> tap ctrl
  it "replays modifiers and keeps the source across alternate repeats" $
    events (map Stroke (shortcut KeyZ) <> alt <> alt <> again)
      `shouldBe` shortcut KeyZ <> shortcut KeyY <> shortcut KeyY <> shortcut KeyZ
  it "does nothing for unknown opposites and honors explicit mappings" $
    events (normal KeyX <> alt <> [Begin b (Alternate (M.singleton KeyX KeyQ)),End b])
      `shouldBe` tap KeyX <> tap KeyQ
  it "keeps live modifier ownership across a repeat" $
    events (map Stroke (shortcut KeyZ) <> [Begin a Same,Stroke (mkPress ctrl),End a,Stroke (mkRelease ctrl)])
      `shouldBe` shortcut KeyZ <> shortcut KeyZ
  it "holds a shared modifier until the last repeat ends" $
    events (map Stroke (shortcut KeyZ) <> [Begin a Same,Begin b (Alternate M.empty),End a,End b])
      `shouldBe` shortcut KeyZ <> [mkPress ctrl,mkPress KeyZ,mkPress KeyY,mkRelease KeyZ,mkRelease KeyY,mkRelease ctrl]
  it "releases the original target after a new stroke" $
    events (normal KeyX <> [Begin a Same] <> normal KeyQ <> [End a] <> again)
      `shouldBe` tap KeyX <> [mkPress KeyX] <> tap KeyQ <> [mkRelease KeyX] <> tap KeyQ
  it "does not release a target still down on another binding" $
    events ([Stroke (mkPress KeyX)] <> again <> [Stroke (mkRelease KeyX)]) `shouldBe` tap KeyX
  it "keeps a modifier held across a nested shortcut and releases it once" $
    events (map Stroke ([mkPress ctrl] <> shortcut KeyC <> [mkRelease ctrl]) <> again)
      `shouldBe` shortcut KeyC <> shortcut KeyC
  it "defers releasing a borrowed modifier until the repeat ends" $
    events (map Stroke ([mkPress ctrl] <> tap KeyC) <> [Begin a Same,Stroke (mkRelease ctrl),End a])
      `shouldBe` [mkPress ctrl] <> tap KeyC <> tap KeyC <> [mkRelease ctrl]
  it "handles nested repeats on one owner and ignores unpaired releases" $
    events (normal KeyX <> [Begin a Same,Begin a Same,End a,End a,End a])
      `shouldBe` tap KeyX <> tap KeyX
  it "includes press-only modifiers without recording raw target presses" $
    events ([Raw (mkPress ctrl),Raw (mkPress ctrl)] <> normal KeyC <>
      [Raw (mkRelease ctrl)] <> map Raw (tap KeyX) <> again)
      `shouldBe` shortcut KeyC <> tap KeyX <> shortcut KeyC
  describe "live repeat bindings" $ do
    let keys = map Right . concatMap tap
    it "repeats the resolved output and preserves history across custom alternates" $
      checkApp "(defsrc a b c z) (deflayer base x (repeat-key) (alternate-repeat (x y)) z)"
        (keys [KeyB,KeyA,KeyC,KeyC,KeyB]) (concatMap tap [KeyX,KeyY,KeyY,KeyX])
    it "remembers the last macro stroke with its modifiers through an alias" $
      checkApp "(defalias rpt (repeat-key)) (defsrc a b z) (deflayer base (tap-macro x C-c) @rpt z)"
        (keys [KeyA,KeyB]) (tap KeyX <> shortcut KeyC <> shortcut KeyC)
    it "uses the original output after a layer switch" $
      checkApp "(defsrc a b c z) (deflayer base left (layer-switch nav) _ z) (deflayer nav up _ (alternate-repeat) z)"
        (keys [KeyA,KeyB,KeyC]) (tap KeyLeft <> tap KeyRight)
    it "applies custom pairs in either direction ahead of defaults" $
      checkApp "(defsrc a b c z) (deflayer base left up (alternate-repeat (left up)) z)"
        (keys [KeyA,KeyC,KeyB,KeyC]) (concatMap tap [KeyLeft,KeyUp,KeyUp,KeyLeft])
    it "repeats a combo from the tap branch of a dual-role button" $
      checkApp "(defsrc j k a z) (deflayer base j k (tap-hold 500 (repeat-key) lctl) z) (defcombo 500 (j k) esc)"
        (map Right ([mkPress KeyJ,mkPress KeyK,mkRelease KeyK,mkRelease KeyJ] <> tap KeyA))
        (tap KeyEsc <> tap KeyEsc)
    it "activates history for a combo-only repeat" $
      checkApp "(defsrc j k a z) (deflayer base j k x z) (defcombo 500 (j k) (repeat-key))"
        (map Right (tap KeyA <> [mkPress KeyJ,mkPress KeyK,mkRelease KeyJ,mkRelease KeyK]))
        (tap KeyX <> tap KeyX)
    it "captures unmapped fallthrough and balances repeat taps inside macros" $
      checkConfigured (\app -> app { _fallThrough = True }) 0
        "(defsrc a z) (deflayer base (tap-macro (repeat-key) (repeat-key)) z)"
        (keys [KeyX,KeyA]) (concat (replicate 3 (tap KeyX)))

module KMonad.OutputSpec (spec) where

import KMonad.Keyboard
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
      tap k = [mkPress k,mkRelease k]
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

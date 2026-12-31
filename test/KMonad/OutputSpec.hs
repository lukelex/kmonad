module KMonad.OutputSpec (spec) where

import KMonad.Keyboard
import KMonad.App.Types (AppCfg(..))
import KMonad.Test.Input
import KMonad.Model.Output
import KMonad.Prelude
import qualified RIO.Map as M
import Test.Hspec

events :: [Intent] -> [KeyEvent]
events = timedEvents . map (0,)

timedEvents :: [(Word64,Intent)] -> [KeyEvent]
timedEvents = go emptyOutput
  where
    go _ [] = []
    go state ((t,i):rest) = let (next,out) = resolve t i state in out <> go next rest

spec :: Spec
spec = do
  it "restores a held Repeat's Shift claim and history after composition" $ do
    let shift = KeyLeftShift
        accent = tap KeyRightAlt <> tap KeyApostrophe <>
                 [mkPress shift] <> tap KeyE <> [mkRelease shift]
        original = [mkPress shift] <> tap KeyX <> [mkRelease shift]
    checkApp "(defsrc a b c z) (deflayer base S-x (repeat-key) (unicode eacute Eacute) z)"
      (map Right (tap KeyA <> [mkPress KeyB] <> tap KeyC <> [mkRelease KeyB] <> tap KeyB))
      (original <> [mkPress shift,mkPress KeyX,mkRelease shift] <> accent <>
       [mkPress shift,mkRelease KeyX,mkRelease shift] <> original)
  it "leaves a pending one-shot for the next key after a Unicode pair" $
    checkApp "(defsrc a b c z) (deflayer base (one-shot-mod lctl) (unicode eacute Eacute) c z)"
      (map Right (concatMap tap [KeyA,KeyB,KeyC,KeyC]))
      (concatMap tap [KeyRightAlt,KeyApostrophe,KeyE] <>
       [mkPress KeyLeftCtrl] <> tap KeyC <> [mkRelease KeyLeftCtrl] <> tap KeyC)
  it "selects the shifted compose sequence and restores either held Shift" $
    forM_ [("lsft",KeyLeftShift),("rsft",KeyRightShift)] $ \(name,k) ->
      checkApp ("(defsrc a b z) (deflayer base (unicode eacute Eacute) " <> name <> " z)")
        (map Right (tap KeyA <> [mkPress KeyB] <> tap KeyA <> [mkRelease KeyB]))
        (concatMap tap [KeyRightAlt,KeyApostrophe,KeyE,k,KeyRightAlt,KeyApostrophe]
          <> [mkPress KeyLeftShift] <> tap KeyE <> [mkRelease KeyLeftShift] <> tap k)
  it "emits ignored strokes but excludes them from repeat and alternate repeat" $
    checkApp ("(defrepeat :ignore (spc lsft)) (defsrc a b c d z) " <>
              "(deflayer base S-x spc (repeat-key) (alternate-repeat (x y)) z)")
      (map Right (concatMap tap [KeyA,KeyB,KeyC,KeyD]))
      ([mkPress KeyLeftShift] <> tap KeyX <> [mkRelease KeyLeftShift] <> concatMap tap [KeySpace,KeyX,KeyY])
  let a = mkPress KeyA
      b = mkPress KeyB
      normal = map Stroke . tap
      again = [Begin a Same,End a]
      alt = [Begin b (Alternate M.empty),End b]
      ctrl = KeyLeftCtrl
      shortcut k = [mkPress ctrl] <> tap k <> [mkRelease ctrl]
  describe "Caps Word" $ do
    let caps = CapsWord (defaultWord 5000)
        shift = KeyLeftShift
        upper k = [mkPress shift] <> tap k <> [mkRelease shift]
        tapAt t k = map (t,) (normal k)
    it "excludes synthetic Shift from Repeat without changing the original letter" $
      checkApp ("(defrepeat :ignore (lsft)) (defsrc a b c z) " <>
                "(deflayer base (caps-word) b (repeat-key) z)")
        (map Right (concatMap tap [KeyA,KeyB,KeyA,KeyC])) (upper KeyB <> tap KeyB)
    it "refreshes expiry on custom continuation and replaces the policy on restart" $ do
      let start = CapsWord (WordOptions 10 StartWord [KeySpace] [KeyDot])
      timedEvents ([(0,start)] <> tapAt 9 KeySpace <> tapAt 18 KeyDot <>
                   tapAt 28 KeyDot <> [(29,caps)] <> tapAt 30 KeyA <> tapAt 31 KeyDot <> tapAt 32 KeyB)
        `shouldBe` tap KeySpace <> upper KeyDot <> tap KeyDot <> upper KeyA <> tap KeyDot <> tap KeyB
    it "switches policies mid-word without leaving Shift on a newly plain letter" $ do
      let restart = CapsWord (WordOptions 0 StartWord [KeyB] [])
      events ([caps,Stroke a,restart] <> normal KeyB <> [Stroke (mkRelease KeyA)] <> normal KeyC)
        `shouldBe` [mkPress shift,a,mkRelease shift] <> tap KeyB <> [mkRelease KeyA] <> upper KeyC
    it "supports explicit start and stop with plain and shifted continuation keys" $
      checkApp ("(defsrc a b c d e f z) (deflayer base " <>
                "(caps-word :mode on :continue (spc -) :shift (1)) (caps-word :mode off) spc - 1 f z)")
        (map Right (concatMap tap [KeyA,KeyA,KeyC,KeyD,KeyE,KeyF,KeyB,KeyB,KeyF]))
        (tap KeySpace <> tap KeyMinus <> upper Key1 <> upper KeyF <> tap KeyF)
    it "capitalizes letters and minus, passes digits and editing keys, and ends on space" $ do
      let keep = [Key1,Key0,KeyKp4,KeyBackspace,KeyDelete]
      events (caps : concatMap normal ([KeyQ,KeyMinus] <> keep <> [KeyM,KeySpace,KeyA]))
        `shouldBe` upper KeyQ <> upper KeyMinus <> concatMap tap keep <> upper KeyM <> tap KeySpace <> tap KeyA
    it "keeps Shift across rolled letters but lifts it before a rolled digit" $
      events (caps : map Stroke [mkPress KeyA,mkPress KeyB,mkRelease KeyA,mkPress Key2,mkRelease KeyB,mkRelease Key2])
        `shouldBe` [mkPress shift,mkPress KeyA,mkPress KeyB,mkRelease KeyA,mkRelease shift,
                    mkPress Key2,mkRelease KeyB,mkRelease Key2]
    it "never lifts user-held Shift on toggle or release" $
      events ([caps,Stroke (mkPress shift)] <> normal KeyA <> [caps,Stroke (mkRelease shift)] <> normal KeyB)
        `shouldBe` upper KeyA <> tap KeyB
    it "leaves shortcuts unchanged and ends the word" $
      events (caps : map Stroke (shortcut KeyC <> tap KeyD)) `shouldBe` shortcut KeyC <> tap KeyD
    it "stores capitalization in repeat history after toggling off" $
      events ([caps] <> normal KeyA <> [caps] <> again) `shouldBe` upper KeyA <> upper KeyA
    it "refreshes the idle interval and expires exactly at the deadline" $
      timedEvents ([(0,CapsWord (defaultWord 100))] <> tapAt 99 KeyA <> tapAt 198 KeyB <> tapAt 298 KeyC)
        `shouldBe` upper KeyA <> upper KeyB <> tap KeyC
    it "supports no idle timeout and reactivation after expiration" $
      timedEvents ([(0,caps),(5000,CapsWord (defaultWord 0))] <> tapAt 90000 KeyX) `shouldBe` upper KeyX
    it "handles all letters and leaves punctuation outside the word" $
      forM_ [KeyA,KeyB,KeyC,KeyD,KeyE,KeyF,KeyG,KeyH,KeyI,KeyJ,KeyK,KeyL,KeyM,
             KeyN,KeyO,KeyP,KeyQ,KeyR,KeyS,KeyT,KeyU,KeyV,KeyW,KeyX,KeyY,KeyZ] $ \k ->
        events (caps : concatMap normal [k,KeyDot,k]) `shouldBe` upper k <> tap KeyDot <> tap k
    it "runs a combo toggle and capitalizes a remapped tap-hold output" $
      checkApp "(defsrc j k a z) (deflayer base j k (tap-hold 500 x lctl) z) (defcombo 500 (j k) (caps-word))"
        (map Right ([mkPress KeyJ,mkPress KeyK,mkRelease KeyJ,mkRelease KeyK] <> tap KeyA <>
                    [mkPress KeyK,mkPress KeyJ,mkRelease KeyJ,mkRelease KeyK])) (upper KeyX)
    it "applies Caps Word to resolved macro strokes and stops at a separator" $
      checkApp "(defalias cap (caps-word :timeout 0)) (defsrc a b z) (deflayer base @cap (tap-macro x - 1 spc y) z)"
        (map Right (tap KeyA <> tap KeyB))
        (upper KeyX <> upper KeyMinus <> tap Key1 <> tap KeySpace <> tap KeyY)
    it "keeps capitalization through layer switches and repeat after toggling off" $
      checkApp "(defsrc a b c d z) (deflayer base (caps-word) (layer-switch nav) _ _ z) (deflayer nav (caps-word) _ f (repeat-key) z)"
        (map Right (concatMap tap [KeyA,KeyB,KeyC,KeyA,KeyD])) (upper KeyF <> upper KeyF)
    it "lets a repeat share synthetic Shift without an early release" $
      events ([caps] <> normal KeyA <> [Begin a Same,Stroke (mkPress KeyB),End a,Stroke (mkRelease KeyB)])
        `shouldBe` upper KeyA <> [mkPress shift,mkPress KeyA,mkPress KeyB,mkRelease KeyA,mkRelease KeyB,mkRelease shift]
  it "ignores empty history, raw keys and modifiers" $
    events (map Raw (tap KeyX) <> normal ctrl <> again <> alt) `shouldBe` tap KeyX <> tap ctrl
  it "replays modifiers and keeps the source across alternate repeats" $
    events (map Stroke (shortcut KeyZ) <> alt <> alt <> again)
      `shouldBe` shortcut KeyZ <> shortcut KeyY <> shortcut KeyY <> shortcut KeyZ
  it "does nothing for unknown opposites and honors explicit mappings" $
    events (normal KeyX <> alt <> [Begin b (Alternate (M.singleton KeyX KeyQ)),End b])
      `shouldBe` tap KeyX <> tap KeyQ
  it "repeats default pairs in both directions and reserves Z/Y for Ctrl" $ do
    forM_ [(KeyLeft,KeyRight),(KeyUp,KeyDown),(KeyHome,KeyEnd),
           (KeyPageUp,KeyPageDown),(KeyBackspace,KeyDelete),(KeyBack,KeyForward),
           (KeyPreviousSong,KeyNextSong)] $ \(x,y) ->
      events (normal x <> alt <> normal y <> alt) `shouldBe` concatMap tap [x,y,y,x]
    events (normal KeyZ <> alt <> normal KeyY <> alt) `shouldBe` tap KeyZ <> tap KeyY
    events (map Stroke (shortcut KeyY) <> alt) `shouldBe` shortcut KeyY <> shortcut KeyZ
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

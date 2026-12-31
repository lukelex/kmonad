module KMonad.DynamicMacroSpec (spec) where

import KMonad.Args.Parser (parseTokens)
import KMonad.Keyboard
import qualified KMonad.Model.DynamicMacro as D
import qualified KMonad.Model.Output as O
import KMonad.Prelude
import KMonad.Test.Input
import Test.Hspec
import Test.QuickCheck (property)

spec :: Spec
spec = do
  let command c d = let (next,_,_) = D.control c d in next
      start = command (D.Record 1) D.emptyDeck
      save = command D.Stop
      play d = let (_,out,_) = D.control (D.Play 1 False) d in out
      keys = concatMap tap
      recorded = save (D.capture 45 (D.capture 10 start (mkPress KeyJ)) (mkRelease KeyJ))
      config = "(defsrc a s d f g h j k z) (deflayer base (macro-record 1) (macro-stop) " <>
               "(macro-play 1) (macro-record 2) (macro-play 2) lsft j k z)"
      run text input = checkApp text (map Right (keys input))
  it "reports recording only while writing a macro" $ do
    let (writing,_,_) = O.macro (D.Record 1) O.emptyOutput
        (saved,_,_) = O.macro D.Stop writing
    map O.recording [O.emptyOutput,writing,saved] `shouldBe` [False,True,False]
  it "rejects invalid slots and options" $
    forM_ ["macro-record 0","macro-record 3","macro-play 12","macro-play 1 :timed x"] $ \body ->
      isLeft (parseTokens ("(defalias x (" <> body <> "))")) `shouldBe` True
  it "round trips arbitrary taps" $ property $ \flags ->
    let events = keys [if b then KeyJ else KeyK | b <- take 512 flags]
    in play (save (foldl' (D.capture 1) start events)) == events
  it "ignores unmatched releases and duplicate presses and closes holds in reverse order" $
    play (save (foldl' (D.capture 1) start [mkRelease KeyX,mkPress KeyA,mkPress KeyA,mkPress KeyB]))
      `shouldBe` [mkPress KeyA,mkPress KeyB,mkRelease KeyB,mkRelease KeyA]
  it "accepts 512 presses and preserves the old slot on overflow" $ do
    let full = foldl' (D.capture 2) (command (D.Record 1) recorded) (keys (replicate 512 KeyK))
        overflow = D.capture 3 full (mkPress KeyA)
    length (play (save full)) `shouldBe` 1024
    D.recording overflow `shouldBe` False
    play (save overflow) `shouldBe` tap KeyJ
  it "schedules relative gaps and invalidates callbacks on restart and stop" $ do
    let (playing,out,timer) = D.control (D.Play 1 True) recorded
        (again,restarted,_) = D.control (D.Play 1 True) playing
        (stopped,cleanup,_) = D.control D.Stop again
        tick d = let (_,es,_) = D.control (D.Tick 2) d in es
    out `shouldBe` [mkPress KeyJ]
    timer `shouldBe` Just (35,D.Tick 2)
    tick playing `shouldBe` [mkRelease KeyJ]
    restarted `shouldBe` [mkRelease KeyJ,mkPress KeyJ]
    cleanup `shouldBe` [mkRelease KeyJ]
    tick again `shouldBe` []
    tick stopped `shouldBe` []
  it "does not release a physical key acquired during timed playback" $ do
    let act c s = let (next,_,_) = O.macro c s in next
        stroke t e s = fst (O.resolve t (O.Stroke e) s)
        saved = act D.Stop (stroke 30 (mkRelease KeyJ) (stroke 1 (mkPress KeyJ) (act (D.Record 1) O.emptyOutput)))
        playing = act (D.Play 1 True) saved
        (held,press) = O.resolve 40 (O.Stroke (mkPress KeyJ)) playing
        (done,out,_) = O.macro D.Stop held
    press <> out `shouldBe` []
    snd (O.resolve 50 (O.Stroke (mkRelease KeyJ)) done) `shouldBe` [mkRelease KeyJ]
  it "limits long gaps and cancels only outstanding claims between batches" $ do
    let clip = save (D.capture 90000 (D.capture 20 (D.capture 0 start (mkPress KeyH))
                       (mkPress KeyJ)) (mkRelease KeyJ))
        (one,_,_) = D.control (D.Play 1 True) (D.capture 1 clip (mkPress KeyX))
        (two,out,timer) = D.control (D.Tick 2) one
        (done,cleanup,remaining) = D.control D.Stop two
    D.awaiting (D.Tick 2) two `shouldBe` True
    out `shouldBe` [mkPress KeyJ]
    timer `shouldBe` Just (60000,D.Tick 2)
    cleanup `shouldBe` [mkRelease KeyJ,mkRelease KeyH]
    remaining `shouldBe` Nothing
    D.awaiting (D.Tick 2) done `shouldBe` False
    let (_,lastBatch,_) = D.control (D.Tick 2) two
    lastBatch `shouldBe` cleanup
  it "keeps slots independent and ignores playback while recording" $
    run config [KeyD,KeyA,KeyJ,KeyS,KeyF,KeyD,KeyK,KeyS,KeyG,KeyD] (keys [KeyJ,KeyK,KeyK,KeyJ])
  it "clears a slot with an empty recording" $
    run config [KeyA,KeyJ,KeyS,KeyA,KeyS,KeyD] (tap KeyJ)
  it "records the complete shifted Unicode pair including Shift suspension and restoration" $ do
    let sequenceOut = keys [KeyRightShift,KeyRightAlt,KeyApostrophe] <>
                      [mkPress KeyLeftShift] <> tap KeyE <> [mkRelease KeyLeftShift] <> tap KeyRightShift
    checkApp ("(defsrc a s d h j z) (deflayer base (macro-record 1) (macro-stop) " <>
              "(macro-play 1) rsft (unicode eacute Eacute) z)")
      (map Right (tap KeyA <> [mkPress KeyH] <> tap KeyJ <> [mkRelease KeyH] <> keys [KeyS,KeyD]))
      (sequenceOut <> sequenceOut)
  it "balances a recording stopped mid-hold and shares physical modifiers" $
    checkApp config (map Right (tap KeyA <> [mkPress KeyH] <> keys [KeyJ,KeyS,KeyD] <> [mkRelease KeyH]))
      ([mkPress KeyLeftShift] <> keys [KeyJ,KeyJ] <> [mkRelease KeyLeftShift])
  it "replays resolved overrides without consuming a one-shot or replacing Repeat history" $
    run ("(defsrc a s d f g j k z) (deflayer base (macro-record 1) (macro-stop) (macro-play 1) " <>
         "(one-shot-mod lsft) (repeat-key) j k z) (defoverride (shift j) x)")
      [KeyA,KeyF,KeyJ,KeyS,KeyK,KeyF,KeyD,KeyG,KeyJ] (keys [KeyX,KeyK,KeyX,KeyK,KeyX])
  it "plays timed releases while input is idle" $
    checkWithDelay 30000 "(defsrc a s d j z) (deflayer base (macro-record 1) (macro-stop) (macro-play 1 :timed true) j z)"
      (map Right (keys [KeyA,KeyJ,KeyS,KeyD]) <> replicate 2 (Left (mkRelease KeyJ)))
      (tap KeyJ <> tap KeyJ)

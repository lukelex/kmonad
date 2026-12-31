module KMonad.ButtonSpec (spec) where

import Control.Monad.State.Strict (State, evalState, gets, modify')
import KMonad.Keyboard
import KMonad.Args.Joiner (joinConfigIO)
import KMonad.Args.Types
import KMonad.Test.Config (cfg, layer, message)
import qualified KMonad.Util.LayerStack as L
import KMonad.Model.Action
import qualified KMonad.Model.Button as B
import KMonad.Prelude
import KMonad.Util (Milliseconds)
import Test.Hspec (Spec, it, shouldBe, shouldThrow)

data Effect = Output KeyEvent | Block Bool | Inject KeyEvent | Pause Milliseconds deriving (Eq, Show)
data World = World { effects :: [Effect], pending :: [Hook Sim] }
newtype Sim a = Sim (State World a) deriving (Functor, Applicative, Monad)

record :: Effect -> Sim ()
record e = Sim $ modify' $ \w -> w { effects = e : effects w }

instance MonadK Sim where
  startLeader _ = error "Leader requires the live recognition source"
  myBinding = pure KeyA
  repeatStroke _ _ = error "unexpected repeat"
  toggleCapsWord _ = error "unexpected Caps Word"
  magicSwap _ _ = error "unexpected modifier swap"
  composePair _ _ = error "unexpected Unicode pair"
  dynamicMacro _ = error "unexpected dynamic macro"
  autocorrect _ = error "unexpected autocorrect"
  pointerAction _ _ = error "unexpected mouse action"

instance MonadKIO Sim where
  emit = record . Output
  hold = record . Block
  register InputHook h = Sim $ modify' $ \w -> w { pending = h : pending w }
  register OutputHook _ = error "unexpected output hook"
  inject = record . Inject
  pause = record . Pause
  layerOp _ = error "unexpected layer operation"
  shellCmd _ = error "unexpected command"

-- Each simulated step consumes a single hook before running its callback
-- so a replacement survives to the next step.
next :: Sim (Hook Sim)
next = Sim $ do
  hs <- gets pending
  modify' $ \w -> w { pending = [] }
  case hs of
    [h] -> pure h
    _ -> error "expected exactly one input hook"

key :: Milliseconds -> KeyEvent -> Sim Catch
key elapsedMs e = next >>= \h -> _keyH h (Trigger elapsedMs e)

expire :: Sim Milliseconds
expire = next >>= \h -> case _hTimeout h of
  Just (Timeout ms fire) -> fire $> ms
  Nothing -> error "expected a timed hook"

scenario :: B.Button -> Sim a -> (a, [Effect], Int)
scenario button steps = evalState run (World [] [])
 where
  Sim run = do
    runAction (button ^. B.pressAction)
    result <- steps
    Sim $ gets $ \w -> (result, reverse (effects w), length (pending w))

spec :: Spec
spec = do
  let joined settings b = do
        let conf = cfg & _KDefCfg %~ (<> settings)
        c <- runRIO (mempty :: LogFunc) $ joinConfigIO
          [conf, KDefSrc (DefSrc Nothing [KEmit KeyA]), layer "base" b]
        maybe (throwString "missing binding") pure (_km c ^? L.inLayer "base" KeyA)
      seqButtons = [KEmit KeyO, KEmit KeyC]
      compose = KComposeSeq seqButtons
      tapped k = [Output (mkPress k), Output (mkRelease k)]
      finish = key 0 (mkRelease KeyA)
      duplicate = [SCmpSeqDelay 1, SCmpSeqDelay 2]
  it "finishes empty and single-character text without a delay or release hook" $
    forM_ [([],[]),([KEmit KeyB],tapped KeyB)] $ \(buttons,out) -> do
      text <- joined [] (KText buttons (Just 5))
      scenario text (pure ()) `shouldBe` ((),out,0)
  it "separates character delays from delays inside a composed character" $ do
    text <- joined [SCmpSeqDelay 3] (KText [KEmit KeyA,compose,KEmit KeyB] (Just 8))
    scenario text (pure ()) `shouldBe`
      ((),tapped KeyA <> [Pause 8] <> tapped KeyRightAlt <> [Pause 3] <>
          tapped KeyO <> [Pause 3] <> tapped KeyC <> [Pause 8] <> tapped KeyB,0)
  it "renews an await on unrelated keys and runs the matching action once" $ do
    let button = B.onPress $ awaitMy Release (emit (mkRelease KeyB) $> Catch)
        unrelated = concat $ replicate 100 [mkPress KeyB, mkRelease KeyB, mkPress KeyA]
    scenario button ((,) <$> mapM (key 1) unrelated <*> finish)
      `shouldBe` ((replicate 300 NoCatch, Catch), [Output (mkRelease KeyB)], 0)
  it "emits the correct pair for every keycode as a nested tap" $
    forM_ [minBound .. maxBound] $ \c -> do
      let b = B.emitB c
      scenario (B.onPress (runAction (b^.B.tapAction))) (pure ())
        `shouldBe` ((), tapped c, 0)
  it "taps the last key immediately when a macro is nested in another macro" $
    forM_ [KTapMacro,KTapMacroRelease] $ \make -> do
      b <- joined [] (KTapMacro [make seqButtons (Just 8), KEmit KeyB] Nothing)
      scenario b (pure ()) `shouldBe`
        ((), tapped KeyO <> [Pause 8] <> tapped KeyC <> [Output (mkPress KeyB)], 1)
  it "only validates duplicate compose delays when a compose binding is used" $ do
    void $ joined duplicate (KEmit KeyA)
    joined duplicate compose `shouldThrow` message "Duplicate setting in 'defcfg': cmp-seq-delay"
    joined (duplicate <> [SCmpSeq compose]) KBlock
      `shouldThrow` message "Duplicate setting in 'defcfg': cmp-seq-delay"
  it "preserves the first button error ahead of an unused compose delay" $
    joined duplicate (KTapMacro [KTrans,compose] Nothing)
      `shouldThrow` message "Encountered 'Transparent' outside of top-level layer"
  it "does not add a delay to empty macros or singleton macros" $ do
    forM_ [KTapMacro,KTapMacroRelease] $ \make -> do
      emptyMacro <- joined [] (make [] (Just 5))
      single <- joined [] (make [KEmit KeyB] (Just 5))
      scenario emptyMacro (pure ()) `shouldBe` ((), [], 0)
      scenario single finish `shouldBe` (Catch, tapped KeyB, 0)
  it "retains the compose prefix delay even for an empty sequence" $ do
    b <- joined [SCmpSeqDelay 5] (KComposeSeq [])
    scenario b finish `shouldBe` (Catch, tapped KeyRightAlt <> [Pause 5], 0)
  it "keeps explicit pauses separate from the delay between macro steps" $ do
    b <- joined [] (KTapMacro [KEmit KeyB, KPause 9, KEmit KeyC] (Just 2))
    scenario b finish `shouldBe` (Catch, tapped KeyB <> [Pause 2,Pause 9,Pause 2] <> tapped KeyC, 0)
  forM_ [([],[]), ([SCmpSeqDelay 0],[]), ([SCmpSeqDelay 7],[Pause 7])] $ \(settings,gap) ->
    it ("places compose delays after the prefix and between keys: " <> show settings) $ do
      b <- joined (SCmpSeq (KEmit KeyF1):settings) compose
      scenario b finish `shouldBe`
        (Catch, tapped KeyF1 <> gap <> tapped KeyO <> gap <> tapped KeyC, 0)
  forM_ [Nothing, Just 0, Just 8] $ \delayMs ->
    it ("preserves macro delay and final release ordering: " <> show delayMs) $ do
      let gap = maybe [] (\d -> [Pause (fromIntegral d)]) delayMs
      normal <- joined [] (KTapMacro seqButtons delayMs)
      onRelease <- joined [] (KTapMacroRelease seqButtons delayMs)
      scenario normal (pure ()) `shouldBe` ((), tapped KeyO <> gap <> [Output (mkPress KeyC)], 1)
      scenario onRelease (pure ()) `shouldBe` ((), tapped KeyO <> gap, 1)
      forM_ [normal,onRelease] $ \b ->
        scenario b finish `shouldBe` (Catch, tapped KeyO <> gap <> tapped KeyC, 0)
  let esc = B.emitB KeyEsc
      ctrl = B.emitB KeyLeftCtrl
      button = B.tapHold 200 esc ctrl
      release = mkRelease KeyA
  it "taps on release just before the deadline" $
    scenario button (key 199 release) `shouldBe`
      (Catch, [Block True, Output (mkPress KeyEsc), Output (mkRelease KeyEsc), Block False], 0)
  it "preserves the remaining timeout across unrelated events" $ do
    let steps = (,,,) <$> key 50 (mkPress KeyB) <*> key 149 (mkRelease KeyB)
                      <*> expire <*> key 10 release
    scenario button steps `shouldBe`
      ((NoCatch, NoCatch, 1, Catch),
       [Block True, Output (mkPress KeyLeftCtrl), Block False, Output (mkRelease KeyLeftCtrl)], 0)
  it "holds immediately on another press for tap-hold-next" $
    scenario (B.tapHoldNext 200 esc ctrl Nothing)
      ((,) <$> key 1 (mkPress KeyB) <*> key 5 release) `shouldBe`
      ((NoCatch, Catch), [Output (mkPress KeyLeftCtrl), Output (mkRelease KeyLeftCtrl)], 0)
  let chordal = B.chordalHold (\a b -> a == KeyA && b == KeyB) 200 esc ctrl
  it "taps on a same-hand press and lets the interrupt proceed once" $
    scenario (chordal Nothing) (key 199 (mkPress KeyB)) `shouldBe`
      (NoCatch, [Block True] <> tapped KeyEsc <> [Block False], 0)
  it "holds before replaying an opposite-hand press" $
    scenario (chordal Nothing) ((,) <$> key 1 (mkPress KeyC) <*> key 2 release)
      `shouldBe` ((Catch,Catch), [Block True, Output (mkPress KeyLeftCtrl), Block False,
        Inject (mkPress KeyC), Output (mkRelease KeyLeftCtrl)], 0)
  it "preserves a chordal deadline across an older release" $
    scenario (chordal (Just (B.emitB KeyLeftAlt)))
      ((,,) <$> key 80 (mkRelease KeyB) <*> expire <*> key 1 release)
      `shouldBe` ((NoCatch,120,Catch), [Block True, Output (mkPress KeyLeftAlt),
        Block False, Output (mkRelease KeyLeftAlt)], 0)
  forM_ [("tap-next-release", B.tapNextRelease esc ctrl),
         ("tap-hold-next-release", B.tapHoldNextRelease 200 esc ctrl Nothing)] $ \(name, b) -> do
    it (name <> " taps when released before a newer key") $
      scenario b ((,) <$> key 10 (mkPress KeyB) <*> key 20 release) `shouldBe`
        ((NoCatch, Catch), [Block True, Output (mkPress KeyEsc), Output (mkRelease KeyEsc), Block False], 0)
    it (name <> " ignores older releases and reinjects the deciding release once") $ do
      let steps = sequence [key 10 (mkPress KeyB), key 20 (mkRelease KeyC),
                            key 10 (mkPress KeyD), key 5 (mkRelease KeyB), key 1 release]
      scenario b steps `shouldBe`
        ([NoCatch, NoCatch, NoCatch, Catch, Catch],
         [Block True, Output (mkPress KeyLeftCtrl), Block False,
          Inject (mkRelease KeyB), Output (mkRelease KeyLeftCtrl)], 0)
  forM_ [(Nothing, KeyLeftCtrl), (Just esc, KeyEsc)] $ \(override, code) ->
    it ("keeps the remaining release timeout and selects " <> show code) $
      scenario (B.tapHoldNextRelease 200 esc ctrl override)
        ((,,,) <$> key 10 (mkPress KeyB) <*> key 20 (mkRelease KeyC) <*> expire <*> key 1 release)
        `shouldBe` ((NoCatch, NoCatch, 170, Catch),
          [Block True, Output (mkPress code), Block False, Output (mkRelease code)], 0)
  let multi = B.multiTap ctrl [(200, esc)]
  it "uses the remaining multi-tap window after release" $
    scenario multi ((,) <$> key 125 release <*> expire) `shouldBe`
      ((Catch, 75), [Block True, Output (mkPress KeyEsc), Output (mkRelease KeyEsc), Block False], 0)
  it "releases the final multi-tap binding on the second release" $
    scenario multi ((,,) <$> key 10 release <*> key 10 (mkPress KeyA) <*> key 10 release)
      `shouldBe` ((Catch, Catch, Catch),
        [Block True, Output (mkPress KeyLeftCtrl), Block False, Output (mkRelease KeyLeftCtrl)], 0)
  it "arms the inner timeout only after the outer tap-hold expires" $
    scenario (B.tapHold 100 esc button) expire `shouldBe`
      (100, [Block True, Block True, Block False], 2)

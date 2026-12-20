module KMonad.ButtonSpec (spec) where

import Control.Monad.State.Strict (State, evalState, gets, modify')
import KMonad.Keyboard
import KMonad.Model.Action
import qualified KMonad.Model.Button as B
import KMonad.Prelude
import KMonad.Util (Milliseconds)
import Test.Hspec (Spec, it, shouldBe)

data Effect = Output KeyEvent | Block Bool | Inject KeyEvent deriving (Eq, Show)
data World = World { effects :: [Effect], pending :: [Hook Sim] }
newtype Sim a = Sim (State World a) deriving (Functor, Applicative, Monad)

record :: Effect -> Sim ()
record e = Sim $ modify' $ \w -> w { effects = e : effects w }

instance MonadK Sim where
  myBinding = pure KeyA

instance MonadKIO Sim where
  emit = record . Output
  hold = record . Block
  register InputHook h = Sim $ modify' $ \w -> w { pending = h : pending w }
  register OutputHook _ = error "unexpected output hook"
  inject = record . Inject
  pause _ = error "unexpected pause"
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

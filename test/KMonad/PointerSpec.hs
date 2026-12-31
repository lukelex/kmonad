{-# LANGUAGE CPP #-}
module KMonad.PointerSpec (spec) where

import KMonad.App.Types (AppCfg(..))
import KMonad.Args.Parser (parseTokens)
import KMonad.Keyboard
import qualified KMonad.Model.Pointer as P
import KMonad.Prelude
import Prelude (iterate)
import KMonad.Test.Input
import Test.Hspec
import Test.QuickCheck (property,chooseInt,forAll)
#ifdef linux_HOST_OS
import Foreign.C.Types

foreign import ccall "check_pointer_frames" checkFrames :: IO CInt
#endif

spec :: Spec
spec = do
#ifdef linux_HOST_OS
  it "writes signed axes, button codes and SYN_REPORT boundaries" $
    checkFrames `shouldReturn` 0
#endif
  let right = P.Move P.Rightward 2 12
      left = P.Move P.Leftward 2 12
      up = P.Move P.Upward 3 12
      button = P.Click P.Primary
      push a = fst . P.change Press a
      run delay text events expected = do
        output <- newIORef []
        let attach sink = withPointer sink (\e -> modifyIORef' output (e:))
            configure app = app { _keySinkDev = attach <$> _keySinkDev app }
        checkConfigured configure delay text (map Right events) expected
        reverse <$> readIORef output
      base = "(defsrc a s d j k z) (deflayer base (mouse-button left) (mouse-button left) " <>
             "(mouse-scroll down) (mouse-move right :speed 2) k z)"
  it "rejects invalid speeds, buttons and directions" $
    forM_ ["mouse-move left :speed 0","mouse-move up :speed 65","mouse-move up :speed 18446744073709551617",
           "mouse-move up :accel 1001","mouse-scroll up :interval 0",
           "mouse-move diagonal","mouse-scroll middle","mouse-button down"] $ \body ->
      isLeft (parseTokens ("(defalias x (" <> body <> "))")) `shouldBe` True
  it "keeps precision movement constant while accelerating and scrolling independently" $ do
    let held = foldr push P.initial [P.Move P.Rightward 1 0, P.Move P.Upward 2 2, P.Scroll P.Upward 3]
        frames = map (snd . P.tick) (iterate (fst . P.tick) held)
    take 3 frames `shouldBe` [[P.Motion 1 (-2)],[P.Motion 1 (-4)],[P.Motion 1 (-4),P.Wheel 0 1]]
    take 1 (drop 299 frames) `shouldBe` [[P.Motion 1 (-8),P.Wheel 0 1]]
  it "restarts one direction without resetting the other acceleration curve" $ do
    let x = P.Move P.Rightward 2 2
        y = P.Move P.Downward 1 3
        held = push x (push y P.initial)
        afterFive = foldl' (\s _ -> fst (P.tick s)) held [1..5 :: Int]
        (remaining,_) = P.change Release x afterFive
    snd (P.tick (push x remaining)) `shouldBe` [P.Motion 2 3]
  it "bounds movement and maintains the wheel period across arbitrary holds" $ property $
    forAll (chooseInt (1,64)) $ \speed -> forAll (chooseInt (0,1000)) $ \ramp ->
    forAll (chooseInt (1,1000)) $ \period -> do
      let held = push (P.Move P.Rightward speed ramp) (push (P.Scroll P.Downward period) P.initial)
          count = 3 * max ramp period + 1
          frames = take count (map (snd . P.tick) (iterate (fst . P.tick) held))
          moves = [x | frame <- frames, P.Motion x 0 <- frame]
          wheels = [i | (i,frame) <- zip [1..] frames, P.Wheel 0 (-1) <- frame]
      length moves `shouldBe` count
      all (\x -> speed <= x && x <= 4 * speed) moves `shouldBe` True
      take 1 (reverse moves) `shouldBe` [if ramp == 0 then speed else 4 * speed]
      wheels `shouldBe` [period,2*period..count]
  it "accelerates to a bounded speed and resets after release" $ do
    let held = push right P.initial
        frames = map (snd . P.tick) (iterate (fst . P.tick) held)
    take 11 frames `shouldBe` replicate 11 [P.Motion 2 0]
    take 12 (drop 11 frames) `shouldBe` replicate 12 [P.Motion 4 0]
    take 200 (drop 35 frames) `shouldBe` replicate 200 [P.Motion 8 0]
    let (stopped,_) = P.change Release right held
    P.moving stopped `shouldBe` False
    snd (P.change Press right stopped) `shouldBe` [P.Motion 2 0]
  it "combines diagonal motion and cancels opposing directions" $ do
    snd (P.tick (push right (push up P.initial))) `shouldBe` [P.Motion 2 (-3)]
    snd (P.tick (push left (push right P.initial))) `shouldBe` []
  it "keeps the original acceleration when a second movement binding is released" $ do
    let held = foldl' (\s _ -> fst (P.tick s)) (push right P.initial) [1..11::Int]
        (shared,extra) = P.change Press right held
        (remaining,removed) = P.change Release right shared
    extra <> removed `shouldBe` []
    snd (P.tick remaining) `shouldBe` [P.Motion 4 0]
  it "repeats both wheel axes every six ticks without drift" $ do
    let held = push (P.Scroll P.Leftward 6) (push (P.Scroll P.Upward 6) P.initial)
    take 120 (map (snd . P.tick) (iterate (fst . P.tick) held))
      `shouldBe` concat (replicate 20 (replicate 5 [] <> [[P.Wheel (-1) 1]]))
  it "balances arbitrary overlapping claims and ignores unmatched releases" $ property $ \flags ->
    let step (s,n) down =
          let (next,es) = P.change (if down then Press else Release) button s
              count = max 0 (n + if down then 1 else -1)
          in (next,count) <$ guard (length es == if (n == 0) /= (count == 0) then 1 else 0)
    in isJust (foldM step (P.initial,0::Int) (flags :: [Bool]))
  it "keeps a drag active across duplicate bindings and a keyboard stroke" $
    run 0 base ([mkPress KeyA,mkPress KeyS,mkRelease KeyA] <> tap KeyK <> tap KeyJ <> [mkRelease KeyS]) (tap KeyK)
      `shouldReturn` [P.ButtonEvent P.Primary Press,P.Motion 2 0,P.ButtonEvent P.Primary Release]
  it "repeats while the input device is idle and stops before the next click" $ do
    events <- run 85000 base (tap KeyJ <> tap KeyA) []
    let (moves,rest) = span (== P.Motion 2 0) events
    length moves `shouldSatisfy` (>1)
    rest `shouldBe` [P.ButtonEvent P.Primary Press,P.ButtonEvent P.Primary Release]
  it "releases outstanding buttons on shutdown" $
    run 0 base [mkPress KeyA] [] `shouldReturn` [P.ButtonEvent P.Primary Press,P.ButtonEvent P.Primary Release]
  it "preserves a one-shot through scrolling and clicks" $
    run 0 "(defsrc a s d k z) (deflayer base (one-shot-mod lsft) (mouse-scroll down) (mouse-button right) k z)"
      (concatMap tap [KeyA,KeyS,KeyD,KeyK]) [mkPress KeyLeftShift,mkPress KeyK,mkRelease KeyK,mkRelease KeyLeftShift]
      `shouldReturn` [P.Wheel 0 (-1),P.ButtonEvent P.Secondary Press,P.ButtonEvent P.Secondary Release]
  it "resets autocorrect on mouse movement before a boundary" $
    run 0 ("(defautocorrect \"teh\" \"the\") (defsrc t e h a spc z)" <>
           "(deflayer base t e h (mouse-move right) spc z)")
      (concatMap tap [KeyT,KeyE,KeyH,KeyA,KeySpace]) (concatMap tap [KeyT,KeyE,KeyH,KeySpace])
      `shouldReturn` [P.Motion 3 0]
  it "releases combo buttons and supports nested tap macros" $
    run 0 ("(defsrc a s k z) (deflayer base a s (tap-macro (mouse-button middle) (mouse-scroll right)) z)" <>
           "(defcombo 500 (a s) (mouse-button left))")
      ([mkPress KeyA] <> tap KeyS <> [mkRelease KeyA] <> tap KeyK) []
      `shouldReturn` [P.ButtonEvent P.Primary Press,P.ButtonEvent P.Primary Release,
                      P.ButtonEvent P.Middle Press,P.ButtonEvent P.Middle Release,P.Wheel 1 0]

module KMonad.LeaderSpec (spec) where

import KMonad.Keyboard
import KMonad.Prelude
import qualified KMonad.Model.Leader as L
import qualified KMonad.Model.LeaderSource as Source
import KMonad.Args.Types
import KMonad.Test.Config
import KMonad.Test.Input
import Test.Hspec
import Test.QuickCheck (property)

spec :: Spec
spec = do
  let plan = either (error . unpack) id $ L.compile 50
        [([KeyA],1::Int),([KeyA,KeyB],2),([KeyW,KeyQ],3)]
      start = L.start 100 plan id L.empty
      step t e = L.advance t (Just e)
      (a,_) = step 120 (mkPress KeyA) start
      (w,_) = step 120 (mkPress KeyW) start
  it "rejects invalid terms, empty and duplicate sequences" $
    forM_ [(0,[[KeyA]]),(60001,[[KeyA]]),(1,[]),(1,[[]]),(1,[[KeyA],[KeyA]])] $
      \(ms,ks) -> isLeft (L.compile ms (map (,()) ks)) `shouldBe` True
  it "renews on presses only and settles the exact prefix at its deadline" $ do
    let (up,decision) = step 160 (mkRelease KeyA) a
    decision `shouldBe` L.Consume
    L.deadline start `shouldBe` Just 150
    L.deadline up `shouldBe` Just 170
    snd (L.advance 169 Nothing up) `shouldBe` L.Consume
    snd (L.advance 170 Nothing up) `shouldBe` L.Fire 1
  it "owns only outstanding releases, including across another activation" $ do
    let (done,result) = step 125 (mkPress KeyB) a
        (one,release) = step 130 (mkRelease KeyB) (L.start 127 plan id done)
        (two,other) = step 131 (mkRelease KeyA) one
    result `shouldBe` L.Fire 2
    release `shouldBe` L.Consume
    other `shouldBe` L.Consume
    snd (step 132 (mkRelease KeyJ) two) `shouldBe` L.Pass
    L.deadline done `shouldBe` Nothing
    L.deadline (L.start 140 plan id two) `shouldBe` Just 177
  it "keeps original capture times on timeout and mismatch" $ do
    let (up,_) = step 140 (mkRelease KeyW) w
        times (L.Replay xs) = map captureTime xs
        times _ = []
    times (snd (L.advance 170 Nothing up)) `shouldBe` map Just [120,140]
    times (snd (step 155 (mkPress KeyX) up)) `shouldBe` map Just [120,140,155]
  it "settles an expired session without consuming the next device event" $ do
    gate <- Source.newGate
    channel <- newTMVarIO (maxBound,mkPress KeyJ)
    Source.activate gate plan (\_ _ -> pure ())
    atomically (Source.receive gate channel) `shouldReturn` Nothing
    Source.route gate maxBound Nothing `shouldReturn` Just []
    atomically (Source.receive gate channel) `shouldReturn` Just (maxBound,mkPress KeyJ)
  describe "live sequences" $ do
    let base = "(defsrc a w q j k z) (defalias ld (leader 500 (w q) @save (j) esc (j k) tab (q q) home) save (tap-macro x y)) (deflayer base @ld b c j k z)"
        run text events = checkApp text (map Right events)
        seqs = concatMap tap
        prefix = tap KeyA
        overlap x y = [mkPress x,mkPress y,mkRelease x,mkRelease y]
    it "validates targets, duplicate sequences and timeout bounds" $ do
      build [layer "base" (KLeader 0 [([KeyA],KBlock)])]
        `shouldThrow` message "Invalid leader: timeout must be 1 to 60000 ms"
      build [layer "base" (KLeader 10 [([KeyA],KBlock),([KeyA],KBlock)])]
        `shouldThrow` message "Invalid leader: duplicate sequence"
      build [layer "base" (KLeader 10 [([KeyA],KTrans)])]
        `shouldThrow` message "Encountered 'Transparent' outside of top-level layer"
    it "matches physical positions before remapping and taps a macro once" $
      run base (seqs [KeyA,KeyW,KeyQ,KeyW,KeyQ]) (seqs [KeyX,KeyY,KeyB,KeyC])
    it "allows repeated members only after release" $
      run base (prefix <> [mkPress KeyQ,mkPress KeyQ,mkRelease KeyQ] <> tap KeyQ) (tap KeyHome)
    it "prefers a longer sequence and suppresses both releases" $
      run base (prefix <> overlap KeyJ KeyK <> tap KeyJ) (seqs [KeyTab,KeyJ])
    it "replays the entire attempt on mismatch, even after an exact prefix" $
      run base (prefix <> overlap KeyJ KeyQ) (overlap KeyJ KeyC)
    it "passes releases for keys already down while collecting a sequence" $
      run base ([mkPress KeyK] <> seqs [KeyA,KeyW] <> [mkRelease KeyK] <> tap KeyQ)
        (seqs [KeyK,KeyX,KeyY])
    it "accepts sequence positions omitted from defsrc" $
      run "(defsrc a z) (deflayer base (leader 500 (j k) esc) z)" (seqs [KeyA,KeyJ,KeyK]) (tap KeyEsc)
    it "settles an exact prefix while idle" $
      checkApp "(defsrc a j z) (deflayer base (leader 10 (j) tab (j k) esc) j z)"
        (map Right (seqs [KeyA,KeyJ]) <> [Left (mkRelease KeyTab)]) (tap KeyTab)
    it "replays incomplete held input on timeout and passes the later release" $
      checkApp "(defsrc a j z) (deflayer base (leader 10 (j k) esc) x z)"
        (map Right (prefix <> [mkPress KeyJ]) <> [Left (mkPress KeyX),Right (mkRelease KeyJ)]) (tap KeyX)
    it "preserves a short tap across a longer leader timeout" $
      checkApp "(defsrc a j z) (deflayer base (leader 80 (j k) esc) (tap-hold 40 x lctl) z)"
        (map Right (seqs [KeyA,KeyJ]) <> [Left (mkRelease KeyX)]) (tap KeyX)
    it "accepts a nested leader started by a successful action" $
      run "(defsrc a j k z) (deflayer base (leader 500 (j) (leader 500 (k) tab)) j k z)"
        (seqs [KeyA,KeyJ,KeyK]) (tap KeyTab)
    it "captures before combos and bypasses recognition on mismatch" $
      run (base <> " (defcombo 500 (j k) del (w k) end)")
        (prefix <> overlap KeyJ KeyK <> prefix <> overlap KeyW KeyK <> overlap KeyJ KeyK)
        (tap KeyTab <> overlap KeyB KeyK <> tap KeyDelete)
    it "can start from a combo and release its members during collection" $
      run "(defsrc a j k z) (deflayer base a j k z) (defcombo 500 (j k) (leader 500 (a) tab))"
        (overlap KeyJ KeyK <> tap KeyA) (tap KeyTab)
    it "executes layer actions before mapping subsequent keys" $
      run "(defsrc a j z) (deflayer base (leader 500 (j) (layer-switch nav)) j z) (deflayer nav _ left z)"
        (seqs [KeyA,KeyJ,KeyJ]) (tap KeyLeft)
    it "finds output features nested in the sequence table" $
      run "(defsrc a j z) (deflayer base (leader 500 (j) (repeat-key)) j z)"
        (seqs [KeyJ,KeyA,KeyJ]) (seqs [KeyJ,KeyJ])
    it "interleaves matches and failures without dropping releases" $ property $ \flags ->
      let cases = take 15 (flags :: [Bool])
          keys b = prefix <> overlap KeyW (if b then KeyQ else KeyK)
          expected b = if b then seqs [KeyX,KeyY] else overlap KeyB KeyK
      in run base (concatMap keys cases) (concatMap expected cases)

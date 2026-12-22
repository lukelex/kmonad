module KMonad.ComboSpec (spec) where

import KMonad.Keyboard
import KMonad.App.Main (runApp)
import KMonad.App.Types (AppCfg(..))
import KMonad.Args.Joiner (joinConfigIO)
import KMonad.Args.Parser (parseTokens)
import KMonad.Args.Types (CfgToken(..))
import KMonad.Test.Config (cfg)
import KMonad.Model.Combo
import KMonad.Prelude
import Test.Hspec
import Test.QuickCheck (property)

-- A marker proves earlier effects have drained. Left waits for a particular
-- output, so an idle deadline must fire without further receiver activity.
checkApp :: Text -> [Either KeyEvent KeyEvent] -> [KeyEvent] -> Expectation
checkApp text steps expected = do
  input <- newIORef (steps <> map Right (tap KeyZ))
  output <- newIORef []
  observed <- newTVarIO []
  done <- newEmptyTMVarIO
  result <- timeout 2000000 $ runRIO (mempty :: LogFunc) $ do
    blocks <- either (throwString . show) pure (parseTokens text)
    c <- joinConfigIO (cfg:blocks)
    let receive = readIORef input >>= \case
          [] -> atomically retrySTM
          Right e:es -> writeIORef input es $> e
          Left e:es -> do
            atomically $ readTVar observed >>= \xs -> unless (e `elem` xs) retrySTM
            writeIORef input es
            receive
    source <- mkKeySource (pure ()) pure (const receive)
    sink <- mkKeySink (pure ()) pure $ \() e -> do
      modifyIORef' output (e:)
      atomically $ do
        modifyTVar' observed (e:)
        when (e == mkRelease KeyZ) $ putTMVar done ()
    let app = AppCfg sink source (_km c) (_fstL c) False False 0 Nothing (_combos c)
    race (runApp app) (atomically $ takeTMVar done)
  result `shouldBe` Just (Right ())
  reverse <$> readIORef output `shouldReturn` (expected <> tap KeyZ)

tap :: Keycode -> [KeyEvent]
tap k = [mkPress k,mkRelease k]

pair :: [KeyEvent]
pair = [mkPress KeyK,mkPress KeyJ,mkRelease KeyK,mkRelease KeyJ]

fixture :: Combos Keycode
fixture = either (error . unpack) id $ compile 30
  [ ([KeyJ,KeyK],KeyEsc)
  , ([KeyJ,KeyK,KeyL],KeyTab)
  , ([KeyA,KeyB],KeySpace)
  ]

replay :: [(Word64, Maybe KeyEvent)] -> [Accepted Keycode]
replay = go fixture
  where
    go _ [] = []
    go c ((t,e):xs) = let (next,out) = advance t e c in out <> go next xs

down, up :: Word64 -> Keycode -> (Word64, Maybe KeyEvent)
down t k = (t,Just (mkPress k))
up t k = (t,Just (mkRelease k))

spec :: Spec
spec = do
  describe "live combo input" $ do
    let base = "(defsrc j k a z) (deflayer base x y (layer-toggle nav) z) (deflayer nav _ _ _ _) "
    it "runs an arbitrary macro once and does not swallow subsequent taps" $
      checkApp (base <> "(defalias m (tap-macro q w)) (defcombo 500 (j k) @m)")
        (map Right (pair <> tap KeyJ <> tap KeyK))
        (tap KeyQ <> tap KeyW <> tap KeyX <> tap KeyY)
    it "wakes on an idle timeout and pairs the eventual physical release" $
      checkApp (base <> "(defcombo 10 (j k) esc)")
        [Right (mkPress KeyJ),Left (mkPress KeyX),Right (mkRelease KeyJ)] (tap KeyX)
    it "keeps the original binding after leaving its layer" $
      checkApp (base <> "(defcombo 500 :layer nav (j k) esc)")
        (map Right (pair <> [mkPress KeyA,mkPress KeyK,mkPress KeyJ,
          mkRelease KeyA,mkRelease KeyJ,mkRelease KeyK]))
        ([mkPress KeyY] <> [mkPress KeyX,mkRelease KeyY,mkRelease KeyX] <> tap KeyEsc)
    it "supports a tap-hold action on a combo" $
      checkApp (base <> "(defcombo 500 (j k) (tap-hold 500 esc lctl))")
        (map Right pair) (tap KeyEsc)
    it "can hold a layer from a combo until the first member goes up" $
      checkApp "(defsrc j k a z) (deflayer base j k a z) (deflayer nav _ _ x _) (defcombo 500 (j k) (layer-toggle nav))"
        (map Right ([mkPress KeyJ,mkPress KeyK] <> tap KeyA <> [mkRelease KeyJ] <> tap KeyA <> [mkRelease KeyK]))
        (tap KeyX <> tap KeyA)
    it "ignores repeated downs and settles a shorter chord without further input" $
      checkApp (base <> "(defcombo 40 (j k) esc (j k a) tab)")
        (map Right [mkPress KeyJ,mkPress KeyJ,mkPress KeyK] <> [Left (mkPress KeyEsc)]
          <> map Right [mkRelease KeyJ,mkRelease KeyK]) (tap KeyEsc)
    it "replays a chord through a dual-role interrupt only once" $
      checkApp "(defsrc j k a z) (deflayer base j k (tap-next-press esc lctl) z) (defcombo 500 (j k) tab)"
        (map Right ([mkPress KeyA] <> pair <> [mkRelease KeyA]))
        ([mkPress KeyLeftCtrl] <> tap KeyTab <> [mkRelease KeyLeftCtrl])
    it "allows a sticky modifier to act on a chord" $
      checkApp "(defsrc j k a z) (deflayer base j k (sticky-key 500 lsft) z) (defcombo 500 (j k) tab)"
        (map Right (tap KeyA <> pair) <> [Left (mkRelease KeyLeftShift)])
        ([mkPress KeyLeftShift] <> tap KeyTab <> [mkRelease KeyLeftShift])
  it "preserves unrelated taps between repeated chords" $ property $ \flags ->
    let inputs = concatMap (\flag -> if flag then pair else tap KeyX) (flags :: [Bool])
        outputs = replay (zip [0..] (map Just inputs))
        normalize (Physical _ e) = e
        normalize (Chord _ s k) = mkKeyEvent s k
    in map normalize outputs == concatMap (\flag -> tap (if flag then KeyEsc else KeyX)) flags
  it "distinguishes virtual releases from their physical source and other rules" $ do
    let e = comboEvent Press KeyJ 1
    releaseFor e `shouldBe` comboEvent Release KeyJ 1
    releaseFor e `shouldNotBe` mkRelease KeyJ
    releaseFor e `shouldNotBe` comboEvent Release KeyJ 2
  it "chooses the longer unordered chord and releases exactly once" $
    replay [down 1 KeyK,down 5 KeyJ,down 30 KeyL,up 40 KeyJ,up 41 KeyL,up 42 KeyK]
      `shouldBe` [Chord 30 Press KeyTab,Chord 40 Release KeyTab]
  it "keeps the deadline relative to the first key" $ do
    let (c,_) = advance 10 (Just (mkPress KeyJ)) fixture
        (d,out) = advance 39 (Just (mkPress KeyK)) c
    deadline d `shouldBe` Just 40
    out `shouldBe` []
    snd (advance 40 Nothing d) `shouldBe` [Chord 39 Press KeyEsc]
  it "expires before a simultaneous press and preserves capture times" $
    replay [down 0 KeyJ,down 30 KeyK,(60,Nothing)]
      `shouldBe` [Physical 0 (mkPress KeyJ),Physical 30 (mkPress KeyK)]
  it "resolves a short chord on early release and allows a fresh press" $
    replay [down 0 KeyJ,down 1 KeyK,up 2 KeyK,down 3 KeyK,up 4 KeyK,up 5 KeyJ]
      `shouldBe` [Chord 1 Press KeyEsc,Chord 2 Release KeyEsc,
                  Physical 3 (mkPress KeyK),Physical 4 (mkRelease KeyK)]
  it "starts a new chord on a failed prefix's interrupt" $
    replay [down 0 KeyK,down 1 KeyA,down 2 KeyB,up 3 KeyA,up 4 KeyK,up 5 KeyB]
      `shouldBe` [Physical 0 (mkPress KeyK),Chord 2 Press KeySpace,
                  Chord 3 Release KeySpace,Physical 4 (mkRelease KeyK)]
  it "rejects duplicate members, unordered duplicate rules and zero terms" $ do
    let invalid = either (const True) (const False)
    invalid (compile 30 [([KeyA,KeyA],())]) `shouldBe` True
    invalid (compile 30 [([KeyA,KeyB],()),([KeyB,KeyA],())]) `shouldBe` True
    invalid (compile 0 []) `shouldBe` True

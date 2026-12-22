module KMonad.ComboSpec (spec) where

import KMonad.Keyboard
import KMonad.Model.Combo
import KMonad.Prelude
import Test.Hspec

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

module KMonad.GestureSpec ( spec ) where

import KMonad.Prelude
import KMonad.Gesture

import Test.Hspec hiding (around)
import Test.QuickCheck (property)
import qualified RIO.Set as S

r :: Either a b -> b
r = fromRight undefined

spec :: Spec
spec = do

  let abc  = tap "a" <> tap "b" <> tap "c"
  let sa   = r $ around "S" (tap "a")
  let csa  = r $ around "C" sa
  let c    = tap "C"
  let sabc = r $ around "S" abc
  let xx   = r $ around "C" (sa <> tap "b")

  describe "gesture" $ do
    it "wraps only absent tags and lists unique tags in ascending order" $
      property $ \xs x -> do
        let g = foldMap tap (xs :: [Int])
        g ^.. tags `shouldBe` S.toList (S.fromList xs)
        if x `elem` xs
          then around x g `shouldBe` Left (OnWithoutOff x)
          else fmap (toList . _gesture) (around x g) `shouldBe`
                 Right ([On x] <> toList (_gesture g) <> [Off x])
    it "accepts overlapping keys and preserves toggle order" $ do
      let xs = [On 'a', On 'b', Off 'a', Off 'b']
      fmap (toList . _gesture) (fromList xs) `shouldBe` Right xs
    it "reports the first invalid toggle or the smallest remaining tag" $ do
      fromList [On 'a', Off 'b', On 'a'] `shouldBe` Left (OffWithoutOn 'b')
      fromList [On 'b', On 'b', Off 'c'] `shouldBe` Left (OnWithoutOff 'b')
      fromList [On 'z', On 'a'] `shouldBe` Left (OnWithoutOff 'a')
      prsGesture "a-( a" `shouldBe` Left (GestureValidateError (OnWithoutOff "a"))

    it "parses \"a b c\" as series of taps" $ do
      prsGesture "a b c" `shouldBe` Right abc

    it "parses \"S-a\" as S held around tap of a" $ do
      prsGesture "S-a" `shouldBe` Right sa

    it "parses \"C-S-a\" as C around S around a" $ do
      prsGesture "C-S-a" `shouldBe` Right csa

    it "parses \"C-(  )-C\" as the press and release of C" $ do
      prsGesture "C-( )-C" `shouldBe` Right c

    it "parser \"C-(S-a b)-C\" as C around shifted-a b" $ do
      prsGesture "C-(S-a b)-C" `shouldBe` Right xx

    it "parses \"S-[a b c]\" as S around taps of a b c" $ do
      prsGesture "S-[a b c]" `shouldBe` Right sabc

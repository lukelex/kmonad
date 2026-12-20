module KMonad.PlatformSpec (spec) where

import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable (peek, pokeByteOff)
import KMonad.Keyboard
import qualified KMonad.Keyboard.IO.Mac.Types as Mac
import qualified KMonad.Keyboard.IO.Windows.Types as Win
import KMonad.Prelude
import qualified RIO.HashMap as M
import Test.Hspec

-- Construct the native layout independently of the output conversion.
macEvent :: Word64 -> (Word32, Word32) -> IO Mac.MacKeyEvent
macEvent s (p,u) = alloca $ \ptr -> do
  pokeByteOff ptr 0 s
  pokeByteOff ptr 8 p
  pokeByteOff ptr 12 u
  peek ptr

spec :: Spec
spec = do
  describe "Windows translation" $ do
    let pairs = Win.winCodeKeyCodeMapping
    it "chooses the lowest keycode for every virtual key and rejects gaps" $
      forM_ ([0..256] <> [maxBound]) $ \code ->
        forM_ [0,1,255] $ \s -> do
          let result = Win.fromWinKeyEvent (Win.mkWinKeyEvent s code)
          case minimumOf (folded . filtered ((== code) . fst) . _2) pairs of
            Nothing -> result `shouldSatisfy` \case
              Left (Win.NoWinKeycodeFrom n) -> n == code
              _ -> False
            Just k -> first show result `shouldBe` Right (mkKeyEvent (if s == 0 then Press else Release) k)
    it "chooses the highest virtual key for each output binding" $
      forM_ [minBound..maxBound] $ \k ->
        forM_ [Press, Release] $ \s -> do
          let result = Win.toWinKeyEvent (mkKeyEvent s k)
          case maximumOf (folded . filtered ((== k) . snd) . _1) pairs of
            Nothing -> result `shouldSatisfy` \case
              Left (Win.NoWinKeycodeTo x) -> x == k
              _ -> False
            Just code -> first show result `shouldBe` Right (Win.mkWinKeyEvent (if s == Press then 0 else 1) code)

  describe "Mac translation" $ do
    let pairs = M.toList (M.fromList Mac.kcMapRaw)
    it "decodes both switch values for every HID binding" $
      forM_ pairs $ \(code,k) ->
        forM_ [(0,Release),(1,Press)] $ \(raw,s) -> do
          e <- macEvent raw code
          fmap (first show) (Mac.fromMacKeyEvent e) `shouldBe` Just (Right (mkKeyEvent s k))
    it "chooses the lowest HID pair for duplicate output keys" $
      forM_ [minBound..maxBound] $ \k ->
        forM_ [(0,Release),(1,Press)] $ \(raw,s) -> do
          let result = Mac.toMacKeyEvent (mkKeyEvent s k)
          case minimumOf (folded . filtered ((== k) . snd) . _1) pairs of
            Nothing -> result `shouldSatisfy` \case
              Left (Mac.NoMacKeycodeTo x) -> x == k
              _ -> False
            Just code -> do
              expected <- macEvent raw code
              first show result `shouldBe` Right expected
    it "ignores keyboard-page sentinels before validating the switch" $
      forM_ [0,1,2,3,65535,maxBound] $ \u -> do
        e <- macEvent 2 (7,u)
        Mac.fromMacKeyEvent e `shouldSatisfy` isNothing
    it "preserves switch and unmapped usage errors in order" $ do
      let check s code expected = do
            e <- macEvent s code
            fmap (first show) (Mac.fromMacKeyEvent e) `shouldBe` Just (Left (show expected))
          bad = (maxBound,maxBound)
      check 2 (7,4) [Mac.BadMacSwitch 2]
      check 1 bad [Mac.NoMacKeycodeFrom bad]
      check 2 bad [Mac.BadMacSwitch 2, Mac.NoMacKeycodeFrom bad]

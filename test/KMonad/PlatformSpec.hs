module KMonad.PlatformSpec (spec) where

import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable (peek, poke, pokeByteOff)
import Data.Time.Clock.System (SystemTime(..))
import KMonad.Keyboard
import qualified KMonad.Keyboard.IO.Linux.Types as Linux
import qualified KMonad.Keyboard.IO.Mac.Types as Mac
import qualified KMonad.Keyboard.IO.Windows.Types as Win
import KMonad.Prelude
import KMonad.Util (using)
import qualified RIO.HashMap as M
import Test.Hspec
import System.IO.Error (userError)

-- Construct the native layout independently of the output conversion.
macEvent :: Word64 -> (Word32, Word32) -> IO Mac.MacKeyEvent
macEvent s (p,u) = alloca $ \ptr -> do
  pokeByteOff ptr 0 s
  pokeByteOff ptr 8 p
  pokeByteOff ptr 12 u
  peek ptr

spec :: Spec
spec = do
  it "encodes Linux output and sync records with the same timestamp" $
    forM_ [MkSystemTime 0 0, MkSystemTime (-1) 999999999, MkSystemTime maxBound 1] $ \now@(MkSystemTime s n) -> do
      let Linux.LinuxKeyEvent syncFields = Linux.sync now
      syncFields `shouldBe` (fromIntegral s,fromIntegral n,0,0,0)
      forM_ [minBound..maxBound] $ \k ->
        forM_ [(Press,1),(Release,0)] $ \(sw,v) -> do
          let Linux.LinuxKeyEvent fields = Linux.toLinuxKeyEvent (mkKeyEvent sw k) now
          fields `shouldBe` (fromIntegral s,fromIntegral n,1,fromIntegral (fromEnum k),v)

  describe "Windows translation" $ do
    let pairs = Win.winCodeKeyCodeMapping
    it "keeps all mapped virtual keys within one byte" $
      map fst pairs `shouldSatisfy` all (<256)
    it "preserves full switch and virtual key fields in a native buffer" $
      alloca $ \ptr -> forM_ [0,1,255] $ \s -> do
        let e = Win.mkWinKeyEvent s 0x12345678
        poke ptr e
        peek ptr `shouldReturn` e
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
    it "rejects unmapped and out-of-range usages on indexed pages" $
      forM_ [(7,255),(7,256),(7,65534),(12,0),(12,65536),(12,maxBound)] $ \code -> do
        e <- macEvent 1 code
        Mac.fromMacKeyEvent e `shouldSatisfy` \case
          Just (Left [Mac.NoMacKeycodeFrom actual]) -> actual == code
          _ -> False
    it "preserves switch and unmapped usage errors in order" $ do
      let check s code expected = do
            e <- macEvent s code
            fmap (first show) (Mac.fromMacKeyEvent e) `shouldBe` Just (Left (show expected))
          bad = (maxBound,maxBound)
      check 2 (7,4) [Mac.BadMacSwitch 2]
      check 1 bad [Mac.NoMacKeycodeFrom bad]
      check 2 bad [Mac.BadMacSwitch 2, Mac.NoMacKeycodeFrom bad]

  describe "device callbacks" $ do
    forM_ ["read","write"] $ \operation ->
      it ("closes both devices and rethrows a failed " <> operation) $ do
        closed <- newIORef ([] :: [Text])
        let close name = modifyIORef' closed (name:)
            failure opName = userError ("failed " <> opName)
            run = runRIO (mempty :: LogFunc) $ flip runContT pure $ do
              src <- using =<< lift (mkKeySource (pure "source") close $ \_ ->
                if operation == "read" then throwIO (failure "read") else pure (mkPress KeyA))
              snk <- using =<< lift (mkKeySink (pure "sink") close $ \_ _ -> throwIO (failure "write"))
              lift $ awaitKey src >>= emitKey snk
        run `shouldThrow` (== failure operation)
        readIORef closed `shouldReturn` ["source","sink"]

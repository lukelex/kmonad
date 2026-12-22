{-# LANGUAGE CPP #-}
module KMonad.LinuxEventSpec (spec) where

import Test.Hspec
#ifdef linux_HOST_OS
import qualified Data.Serialize as S
import KMonad.Keyboard.IO.Linux.DeviceSource (decode64)
import KMonad.Keyboard.IO.Linux.Types
import KMonad.Prelude
import qualified RIO.ByteString as B
import Test.QuickCheck (arbitrary, forAll, vectorOf)

spec :: Spec
spec = do
  it "decodes a little-endian KEY_A press" $
    (fromLinuxKeyEvent <$> decode64 (B.replicate 16 0 <> B.pack [1,0,30,0,1,0,0,0]))
      `shouldBe` Right (Just (mkPress KeyA))
  forM_ [0, 1, 15, 23, 24, 25, 48] $ \n ->
    it ("preserves all fields and errors for " <> show n <> " bytes") $
      forAll (vectorOf n arbitrary) $ \bytes -> do
        let bs = B.pack bytes
            original = S.decode (B.reverse bs) :: Either String (Int32, Word16, Word16, Word64, Word64)
            expected = (\(v,c,t,u,s) -> linuxKeyEvent (s,u,t,c,v)) <$> original
        show (decode64 bs) `shouldBe` show expected
#else
import Prelude (pure)

spec :: Spec
spec = pure ()
#endif

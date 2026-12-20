module KMonad.TimeSpec (spec) where

import Data.Time.Clock (diffUTCTime)
import Data.Time.Clock.System
import KMonad.Prelude
import KMonad.Util
import Test.Hspec
import Test.QuickCheck (property)

spec :: Spec
spec = describe "elapsed milliseconds" $ do
  let check a b = (a,b,tDiff a b) `shouldBe`
        (a,b,round (diffUTCTime (systemToUTCTime b) (systemToUTCTime a) * 1000))
  it "agrees with UTC subtraction for arbitrary seconds and nanoseconds" $
    property $ \s n t m -> do
      check (MkSystemTime s n) (MkSystemTime t m)
      check (MkSystemTime s (n `mod` 1000000000)) (MkSystemTime t (m `mod` 1000000000))
  it "rounds ties to even across second and day boundaries in either direction" $
    forM_ [minBound, -1, 0, 86399, maxBound - 1] $ \s ->
      forM_ [0, 500000, 1500000, 998500000, 999500000, 1000500000, maxBound] $ \n ->
        forM_ [0, 1, 500000, 999999999] $ \m -> do
          let a = MkSystemTime s n
              b = MkSystemTime (s+1) m
          check a b
          check b a
  it "preserves conversion to machine-sized milliseconds at the timestamp limits" $
    check (MkSystemTime minBound 1) (MkSystemTime maxBound 999999999)

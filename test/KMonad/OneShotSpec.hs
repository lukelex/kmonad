module KMonad.OneShotSpec (spec) where

import KMonad.Keyboard
import KMonad.Prelude hiding (use)
import qualified KMonad.Model.OneShot as S
import Test.Hspec hiding (pending)

spec :: Spec
spec = do
  let shift = S.Mod KeyLeftShift
      nav = S.Layer "nav"
      down t = S.update 0 (S.Down t)
      up t = S.update 10 (S.Up t 100)
      arm t = up t . down t
      pending = arm shift S.initial
      use t = snd . S.commit t
  it "starts the timeout at release and expires at the exact deadline" $ do
    S.timed pending `shouldBe` True
    use 109 pending `shouldBe` [KeyLeftShift]
    use 110 pending `shouldBe` []
    use 110 (S.update 110 (S.Down shift) pending) `shouldBe` [KeyLeftShift]
  it "consumes stacked targets together and leaves a held layer active" $ do
    let state = down nav (arm (S.Mod KeyLeftCtrl) pending)
        (next,mods) = S.commit 12 state
    mods `shouldBe` [KeyLeftShift,KeyLeftCtrl]
    S.layers next `shouldBe` ["nav"]
    S.layers (up nav next) `shouldBe` []
    use 13 next `shouldBe` []
  it "counts overlapping bindings for the same target" $ do
    let state = up shift (down shift (down shift S.initial))
        (next,_) = S.commit 12 state
    use 500 next `shouldBe` [KeyLeftShift]
    use 500 (up shift next) `shouldBe` []
  it "locks on a double tap, unlocks on the third, and ignores stale releases" $ do
    let locked = arm shift pending
    S.timed locked `shouldBe` False
    use 500 (fst (S.commit 200 locked)) `shouldBe` [KeyLeftShift]
    use 12 (arm shift locked) `shouldBe` []
    use 12 (up shift (S.update 10 S.Cancel locked)) `shouldBe` []
  it "supports independent deadlines and zero for no expiry" $ do
    let state = S.update 20 (S.Up nav 0) (down nav pending)
    S.layers (S.expire 500 state) `shouldBe` ["nav"]
    use 500 state `shouldBe` []

module KMonad.PipelineSpec (spec) where

import Control.Monad (replicateM)
import KMonad.Keyboard
import KMonad.Model.Action hiding (timeout)
import qualified KMonad.Model.Dispatch as D
import KMonad.Model.EventSrc
import qualified KMonad.Model.Hooks as H
import qualified KMonad.Model.Sluice as S
import KMonad.Prelude
import Test.Hspec
import Test.QuickCheck (property)

type App = RIO LogFunc

-- Keep individual filtered steps observable, including timeouts.
step :: EventSrc App -> App (Maybe KeyEvent)
step EventSrc{tryESrc, postESrc} = atomically tryESrc >>= postESrc

pipeline :: (TMVar KeyEvent -> D.Dispatch -> H.Hooks -> S.Sluice -> App ()) -> IO ()
pipeline checkPipeline = do
  result <- timeout 2000000 $ runRIO mempty $ flip runContT pure $ do
    input <- newEmptyTMVarIO
    d <- D.mkDispatch (toESrc input)
    h <- H.mkHooks (D.pull d)
    s <- S.mkSluice (H.pull h)
    lift $ checkPipeline input d h s
  result `shouldBe` Just ()

spec :: Spec
spec = do
  it "drains replay batches before ready input, preserving order and duplicates" $
    property $ \batches -> pipeline $ \input d _ s -> do
      let events = map (map (\down -> if down then mkPress KeyA else mkRelease KeyA)) batches
          end = mkPress KeyB
      atomically $ putTMVar input end
      mapM_ (D.rerun d) events
      actual <- replicateM (1 + length (concat events)) (pullESrc (S.pull s))
      liftIO $ actual `shouldBe` (concat events <> [end])

  it "replays buffered events exactly once after the last unblock" $
    pipeline $ \input d _ s -> do
      let events = [mkPress KeyA, mkRelease KeyA, mkPress KeyA]
      S.block s
      S.block s
      D.rerun d events
      blocked <- replicateM 3 (step (S.pull s))
      partial <- S.unblock s
      atomically $ putTMVar input (mkRelease KeyA)
      lastEvent <- step (S.pull s)
      S.unblock s >>= D.rerun d
      atomically $ putTMVar input (mkPress KeyB)
      actual <- replicateM 5 (pullESrc (S.pull s))
      liftIO $ do
        blocked `shouldBe` replicate 3 Nothing
        partial `shouldBe` []
        lastEvent `shouldBe` Nothing
        actual `shouldBe` (events <> [mkRelease KeyA, mkPress KeyB])

  it "runs every hook once and defers new hooks to the next event" $
    pipeline $ \_ d h s -> do
      seen <- newIORef []
      let record t = modifyIORef' seen (_event t :)
      H.register h $ Hook Nothing $ \t -> do
        record t
        H.register h $ Hook Nothing $ \t' -> record t' $> Catch
        pure Catch
      H.register h $ Hook Nothing $ \t -> record t $> NoCatch
      D.rerun d [mkPress KeyA, mkRelease KeyA, mkPress KeyB]
      actual <- pullESrc (S.pull s)
      calls <- readIORef seen
      liftIO $ do
        actual `shouldBe` mkPress KeyB
        calls `shouldBe` [mkRelease KeyA, mkPress KeyA, mkPress KeyA]

  forM_ [0,1] $ \ms ->
    it ("removes the hook before running its " <> show ms <> " timeout action") $
      pipeline $ \_ d h s -> do
        let expired = D.rerun d [mkPress KeyA]
        H.register h $ Hook (Just (Timeout ms expired)) (const (pure Catch))
        actual <- pullESrc (S.pull s)
        liftIO $ actual `shouldBe` mkPress KeyA

  it "delivers every timer in a burst exactly once" $
    pipeline $ \_ _ h s -> do
      calls <- newIORef []
      let ids = [1..32 :: Int]
      forM_ ids $ \i -> do
        let fire = modifyIORef' calls (i:)
        H.register h $ Hook (Just (Timeout 1 fire)) (const (pure Catch))
      results <- replicateM (length ids) (step (S.pull s))
      actual <- readIORef calls
      liftIO $ do
        results `shouldBe` replicate (length ids) Nothing
        actual `shouldMatchList` ids

  it "ignores a timeout if the key callback already consumed its hook" $
    pipeline $ \_ d h s -> do
      -- Select the key first, then install a timer before processing the key.
      D.rerun d [mkPress KeyA]
      case S.pull s of
        EventSrc{tryESrc, postESrc} -> do
          key <- atomically tryESrc
          expired <- newIORef False
          H.register h $ Hook (Just (Timeout 1 (writeIORef expired True))) (const (pure Catch))
          result <- postESrc key
          stale <- step (S.pull s)
          fired <- readIORef expired
          liftIO $ do
            result `shouldBe` Nothing
            stale `shouldBe` Nothing
            fired `shouldBe` False

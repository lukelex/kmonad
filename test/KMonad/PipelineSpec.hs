module KMonad.PipelineSpec (spec) where

import Control.Monad (replicateM)
import GHC.Conc (catchSTM, throwSTM)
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

data Ready = Ready deriving Show
instance Exception Ready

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
  it "runs all hooks in registration order across hash bucket boundaries" $
    pipeline $ \_ d h s -> do
      seen <- newIORef []
      let ids = [1..100 :: Int]
      forM_ ids $ \i -> H.register h $ Hook Nothing $ \_ ->
        modifyIORef' seen (i:) $> Catch
      D.rerun d [mkPress KeyA]
      result <- step (S.pull s)
      actual <- readIORef seen
      liftIO $ do
        result `shouldBe` Nothing
        reverse actual `shouldBe` ids
  it "runs unblocked batches before the interrupted release and original replay tail" $
    pipeline $ \_ d _ s -> do
      D.rerun d [mkPress KeyC]
      D.rerun d [mkRelease KeyC]
      D.beforeEvent d (mkRelease KeyA) $ do
        D.rerun d [mkPress KeyB]
        D.rerun d [mkRelease KeyB]
      actual <- replicateM 5 (pullESrc (S.pull s))
      liftIO $ actual `shouldBe` [mkPress KeyB,mkRelease KeyB,mkRelease KeyA,mkPress KeyC,mkRelease KeyC]

  forM_ [False,True] $ \timed ->
    it ("uses ordinary tap timers without a captured press, timeline=" <> show timed) $
      pipeline $ \_ d h _ -> do
        hooks <- if timed then newTVarIO Nothing >>= \b -> H.withCaptureTime d b h else pure h
        H.registerTap hooks (Hook (Just (Timeout 1 (D.rerun d [mkPress KeyA]))) (const (pure Catch)))
        actual <- pullESrc (H.pull hooks)
        liftIO $ actual `shouldBe` mkPress KeyA

  forM_ [(119,False),(120,True),(121,True)] $ \(t,expired) ->
    it ("orders buffered input at " <> show t <> " ms against a 120 ms deadline") $
      pipeline $ \_ d h _ -> do
        barrier <- newTVarIO Nothing
        timed <- H.withCaptureTime d barrier h
        result <- newEmptyTMVarIO
        let record b = atomically $ putTMVar result b
        D.rerun d [capturedAt 100 (mkPress KeyA),capturedAt t (mkRelease KeyA)]
        _ <- pullESrc (H.pull timed)
        H.registerTap timed (Hook (Just (Timeout 20 (record True)))
          (\_ -> record False $> NoCatch))
        released <- pullESrc (H.pull timed)
        actual <- atomically $ takeTMVar result
        liftIO $ do
          actual `shouldBe` expired
          captureTime released `shouldBe` Just t
          released `shouldBe` mkRelease KeyA

  it "restores the replay head when a transaction rolls back" $
    pipeline $ \input d _ s -> do
      atomically $ putTMVar input (mkPress KeyC)
      D.rerun d [mkPress KeyA,mkRelease KeyA]
      case S.pull s :: EventSrc App of
        EventSrc{tryESrc} -> atomically $
          catchSTM (tryESrc >> throwSTM Ready) (\Ready -> pure ())
      firstEvent <- pullESrc (S.pull s)
      D.rerun d [mkPress KeyB]
      rest <- replicateM 3 (pullESrc (S.pull s))
      liftIO $ (firstEvent:rest) `shouldBe`
        [mkPress KeyA,mkRelease KeyA,mkPress KeyB,mkPress KeyC]

  it "can complete a waiting pull with replay alone" $
    pipeline $ \_ d _ s -> do
      (actual, ()) <- concurrently (pullESrc (S.pull s)) (D.rerun d [mkRelease KeyB])
      liftIO $ actual `shouldBe` mkRelease KeyB

  it "does not run upstream post-processing for a replayed key" $ do
    calls <- newIORef (0 :: Int)
    let source = EventSrc (pure ()) $ \() -> modifyIORef' calls (+1) $> Just (mkPress KeyA)
    runRIO (mempty :: LogFunc) $ runContT (D.mkDispatch source) $ \d -> do
      D.rerun d [mkRelease KeyB]
      actual <- replicateM 2 (pullESrc (D.pull d))
      liftIO $ actual `shouldBe` [mkRelease KeyB,mkPress KeyA]
    readIORef calls `shouldReturn` 1

  it "renews one hook per event without losing the remaining replay batch" $
    pipeline $ \_ d h s -> do
      seen <- newIORef []
      let renew = H.register h $ Hook Nothing $ \t -> do
            modifyIORef' seen (_event t :)
            if isPress (_event t) then renew $> Catch else pure NoCatch
          events = replicate 100 (mkPress KeyB) <> [mkRelease KeyA]
      renew
      D.rerun d (events <> [mkRelease KeyB])
      outputs <- replicateM 2 (pullESrc (S.pull s))
      actual <- readIORef seen
      liftIO $ do
        reverse actual `shouldBe` events
        outputs `shouldBe` [mkRelease KeyA,mkRelease KeyB]

  it "services ready timers, replay, and upstream input in that order" $
    pipeline $ \input d h s -> do
      H.register h (Hook (Just (Timeout 1 (pure ()))) (const (pure Catch)))
      case S.pull s :: EventSrc App of
        EventSrc{tryESrc} -> atomically $
          catchSTM (tryESrc >> throwSTM Ready) (\Ready -> pure ())
      D.rerun d [mkPress KeyB]
      atomically $ putTMVar input (mkPress KeyC)
      results <- replicateM 3 (step (S.pull s))
      liftIO $ results `shouldBe` [Nothing, Just (mkPress KeyB), Just (mkPress KeyC)]

  it "drains replay batches before ready input, preserving order and duplicates" $
    property $ \batches -> pipeline $ \input d _ s -> do
      let events = map (map (\down -> if down then mkPress KeyA else mkRelease KeyA)) batches
          end = mkPress KeyB
      atomically $ putTMVar input end
      mapM_ (D.rerun d) events
      actual <- replicateM (1 + length (concat events)) (pullESrc (S.pull s))
      liftIO $ actual `shouldBe` (concat events <> [end])

  it "drains nested blocks in FIFO order and starts the next block empty" $
    property $ \batches -> pipeline $ \_ d _ s -> do
      let groups = map (map (\down -> if down then mkPress KeyA else mkRelease KeyA)) batches
      S.block s
      forM_ groups $ \events -> do
        S.block s
        D.rerun d events
        buffered <- replicateM (length events) (step (S.pull s))
        liftIO $ buffered `shouldBe` replicate (length events) Nothing
      partial <- replicateM (length groups) (S.unblock s)
      drained <- S.unblock s
      S.block s
      next <- S.unblock s
      liftIO $ do
        partial `shouldBe` replicate (length groups) []
        drained `shouldBe` concat groups
        next `shouldBe` []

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

  it "continues after a catch even when every callback catches" $
    pipeline $ \_ d h s -> do
      seen <- newIORef []
      let ids = [1..64 :: Int]
      forM_ ids $ \i -> H.register h $ Hook Nothing $ \_ ->
        modifyIORef' seen (i:) $> Catch
      D.rerun d [mkPress KeyA, mkRelease KeyA]
      actual <- pullESrc (S.pull s)
      calls <- readIORef seen
      liftIO $ do
        actual `shouldBe` mkRelease KeyA
        calls `shouldMatchList` ids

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

  it "prioritizes a ready timeout over a ready key without losing the key" $
    pipeline $ \input _ h s -> do
      fired <- newIORef False
      H.register h $ Hook (Just (Timeout 1 (writeIORef fired True))) (const (pure Catch))
      case S.pull s :: EventSrc App of
        EventSrc{tryESrc} -> atomically $ do
          -- Roll back the take once the timer is ready, then queue the key
          -- in the same transaction. No wall-clock assumptions are needed.
          catchSTM (tryESrc >> throwSTM Ready) (\Ready -> pure ())
          putTMVar input (mkPress KeyA)
      firstStep <- step (S.pull s)
      expired <- readIORef fired
      secondStep <- step (S.pull s)
      liftIO $ (firstStep, expired, secondStep) `shouldBe` (Nothing, True, Just (mkPress KeyA))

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
          -- A consumed timer may be dropped before it reaches the queue.
          -- Observe a later live deadline instead of waiting for a stale step.
          H.register h $ Hook (Just (Timeout 10 (D.rerun d [mkPress KeyB]))) (const (pure Catch))
          next <- pullESrc (S.pull s)
          fired <- readIORef expired
          liftIO $ do
            result `shouldBe` Nothing
            next `shouldBe` mkPress KeyB
            fired `shouldBe` False

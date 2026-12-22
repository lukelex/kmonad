-- | Leader scheduling belongs to the input loop. The receiver only stamps
-- events; no action runs on a timer or receiver thread.
module KMonad.Model.LeaderSource (Gate, newGate, activate, receive, route) where

import GHC.Clock (getMonotonicTimeNSec)
import KMonad.Keyboard
import qualified KMonad.Model.Leader as L
import KMonad.Prelude

data Gate = Gate
  { current :: TVar (L.State (Word64 -> IO ()))
  , alarm :: IORef (Maybe (Word64,TVar Bool))
  , wake :: TVar (Maybe (TVar Bool))
  }

newGate :: MonadIO m => m Gate
newGate = Gate <$> newTVarIO L.empty <*> newIORef Nothing <*> newTVarIO Nothing

clock :: IO Word64
clock = (`div` 1000000) <$> getMonotonicTimeNSec

activate :: Gate -> L.Plan a -> (a -> Word64 -> IO ()) -> IO ()
activate gate plan run = do
  now <- clock
  old <- readTVarIO (current gate)
  install gate (L.start now plan run old)

-- Reuse an earlier wakeup when a sequence extends its deadline or the
-- user starts a new sequence. A stale wakeup only rechecks the clock.
install :: Gate -> L.State (Word64 -> IO ()) -> IO ()
install gate next = do
  timer <- for (L.deadline next) $ \end -> do
    old <- readIORef (alarm gate)
    now <- clock
    case old of
      Just (scheduled,flag) | now < scheduled && scheduled <= end -> pure flag
      _ -> do
        flag <- registerDelay (fromIntegral (end - min end now) * 1000)
        writeIORef (alarm gate) (Just (end,flag))
        pure flag
  atomically $ do
    writeTVar (current gate) next
    writeTVar (wake gate) timer

-- Leave a post-deadline key in the channel until expiry has been handled.
-- Earlier captured input wins even when the wall timer is already ready.
receive :: Gate -> TMVar (Word64,KeyEvent) -> STM (Maybe (Word64,KeyEvent))
receive gate channel = incoming `orElse` idle
  where
    incoming = do
      (t,_) <- readTMVar channel
      end <- L.deadline <$> readTVar (current gate)
      if maybe False (<= t) end then pure Nothing else Just <$> takeTMVar channel
    idle = readTVar (wake gate) >>= \case
      Nothing -> retrySTM
      Just flag -> readTVar flag >>= \ready -> if ready then pure Nothing else retrySTM

-- Nothing delegates to combo recognition. A replay batch goes straight to
-- Dispatch, so a failed sequence can never turn into a combo.
route :: MonadIO m => Gate -> Word64 -> Maybe KeyEvent -> m (Maybe [KeyEvent])
route gate now input = liftIO $ do
  old <- readTVarIO (current gate)
  case L.advance now input old of
    (_,L.Pass) -> pure Nothing
    (next,decision) -> do
      install gate next
      case decision of
        L.Fire run -> run now $> Just []
        L.Replay es -> pure (Just es)
        _ -> pure (Just [])

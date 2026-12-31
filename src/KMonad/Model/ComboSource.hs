-- | Only fresh device events pass through recognition. Dispatch replay
-- and injected events already carry their resolved identities.
module KMonad.Model.ComboSource (comboSource) where

import GHC.Clock (getMonotonicTimeNSec)
import KMonad.Keyboard
import KMonad.Model.BEnv
import KMonad.Model.Combo
import KMonad.Model.EventSrc
import qualified KMonad.Model.LeaderSource as Leader
import KMonad.Model.Keymap (Keymap, topLayer, notePress)
import KMonad.Prelude
import KMonad.Util (launch_)
import qualified RIO.Map as M
import qualified RIO.Set as S
import qualified RIO.Vector.Boxed as V

comboSource :: HasLogFunc e
  => Bool -> KeySource -> Keymap -> Map (Maybe LayerTag) (Combos Int) -> V.Vector BEnv -> Maybe Leader.Gate
  -> ContT r (RIO e) (EventSrc (RIO e), TVar (Maybe Word64))
comboSource controlled src km plans bindings gate = do
  base <- maybe (throwString "Missing global combo plan") pure (M.lookup Nothing plans)
  channel <- newEmptyTMVarIO
  launch_ "receiver_proc" $ do
    e <- awaitKey src
    t <- liftIO clock
    atomically $ putTMVar channel (t,e)
  state <- newIORef (base,S.empty)
  ready <- newTVarIO []
  undecided <- newTVarIO Nothing
  alarm <- newTVarIO Nothing
  let incoming = maybe (Just <$> takeTMVar channel) (`Leader.receive` channel) gate
      takeNext = readTVar ready >>= \case
        e:es -> writeTVar ready es $> Left e
        [] -> Right <$> (incoming `orElse` do
          timer <- readTVar alarm
          case timer of
            Nothing -> retrySTM
            Just flag -> readTVar flag >>= \fired -> if fired then pure Nothing else retrySTM)
      handleNext (Left e) = pure (Just e)
      handleNext (Right item) = do
        (c,held) <- readIORef state
        (t,input) <- case item of
          Just (time,e) -> pure (time,Just e)
          Nothing -> (,Nothing) <$> liftIO clock
        let repeated e = isPress e && S.member (e^.keycode) held
            track e = (if isPress e then S.insert else S.delete) (e^.keycode) held
        when controlled $ for_ input $ \e ->
          when (isPress e && not (repeated e)) (notePress km (e^.keycode))
        if maybe False repeated input then pure Nothing else case gate of
          Nothing -> recognize c (maybe held track input) t input []
          Just g -> Leader.route g t input >>= \case
            Just events | isJust input -> do
              writeIORef state (c,maybe held track input)
              deliver events
            other -> recognize c (maybe held track input) t input (fromMaybe [] other)
      recognize c held t input replayed = do
        active <- if M.size plans == 1 then pure c else do
          layer <- topLayer km
          pure (selectPlan (M.findWithDefault base (Just layer) plans) c)
        let (next,batch) = advance t input active
        when (deadline c /= deadline next) $ atomically $ writeTVar undecided (pendingSince next)
        writeIORef state (next,held)
        -- Reuse an earlier wakeup across rapid chords. When it fires,
        -- advance rechecks the current deadline before settling anything.
        -- This bounds outstanding RTS timers even for a long combo term.
        when (isNothing input) $ atomically $ writeTVar alarm Nothing
        for_ (deadline next) $ \end -> do
          scheduled <- readTVarIO alarm
          unless (isJust scheduled) $ do
            now <- liftIO clock
            timer <- registerDelay (if end <= now then 0 else fromIntegral (end-now)*1000)
            atomically $ writeTVar alarm (Just timer)
        events <- for batch $ \case
          Physical time e -> pure (capturedAt time e)
          Chord time s i -> case bindings V.!? i of
            Nothing -> throwString "Missing combo binding"
            Just b -> pure (capturedAt time (comboEvent s (b^.binding) i))
        deliver (if null replayed then events else events <> replayed)
      deliver events = case events of
        [] -> pure Nothing
        e:es -> do
          unless (null es) $ atomically $ writeTVar ready es
          pure (Just e)
  pure (EventSrc takeNext handleNext, undecided)
  where clock = (`div` 1000000) <$> getMonotonicTimeNSec

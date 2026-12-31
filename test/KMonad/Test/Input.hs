module KMonad.Test.Input (checkApp, checkWithDelay, checkConfigured, tap) where

import KMonad.App.Main (runApp)
import KMonad.App.Types (AppCfg(..))
import KMonad.Args.Joiner (joinConfigIO)
import KMonad.Args.Parser (parseTokens)
import KMonad.Args.Types (CfgToken(..))
import KMonad.Keyboard
import KMonad.Prelude
import qualified RIO.List as L
import KMonad.Test.Config (cfg)
import Test.Hspec

-- A marker proves earlier effects have drained. Left waits for a particular
-- output, so an idle deadline must fire without further receiver activity.
checkApp :: Text -> [Either KeyEvent KeyEvent] -> [KeyEvent] -> Expectation
checkApp = checkWithDelay 0

checkWithDelay :: Int -> Text -> [Either KeyEvent KeyEvent] -> [KeyEvent] -> Expectation
checkWithDelay = checkConfigured id

checkConfigured :: (AppCfg -> AppCfg) -> Int -> Text -> [Either KeyEvent KeyEvent] -> [KeyEvent] -> Expectation
checkConfigured configure delayBeforeRelease text steps expected = do
  input <- newIORef (steps <> map Right (tap KeyZ))
  output <- newIORef []
  observed <- newTVarIO []
  done <- newEmptyTMVarIO
  result <- timeout 2000000 $ runRIO (mempty :: LogFunc) $ do
    blocks <- either (throwString . show) pure (parseTokens text)
    c <- joinConfigIO (cfg:blocks)
    let receive = readIORef input >>= \case
          [] -> atomically retrySTM
          Right e:es -> do
            when (delayBeforeRelease > 0 && e == mkRelease KeyJ) $
              threadDelay delayBeforeRelease
            writeIORef input es $> e
          Left e:es -> do
            atomically $ do
              xs <- readTVar observed
              unless (e `elem` xs) retrySTM
              writeTVar observed (L.delete e xs)
            writeIORef input es
            receive
    source <- mkKeySource (pure ()) pure (const receive)
    sink <- mkKeySink (pure ()) pure $ \() e -> do
      modifyIORef' output (e:)
      atomically $ do
        modifyTVar' observed (e:)
        when (e == mkRelease KeyZ) $ putTMVar done ()
    let app = AppCfg sink source (_km c) (_fstL c) False False 0 Nothing (_combos c) (_needsHistory c) (_overridePlan c) (_needsFlow c) (_needsQuickTap c) (_needsSwap c) (_needsKeyLock c) (_needsLeader c) (_layerRules c) (_needsOneShot c) (_corrections c)
                     (_repeatIgnore c)
    race (runApp (configure app)) (atomically $ takeTMVar done)
  result `shouldBe` Just (Right ())
  reverse <$> readIORef output `shouldReturn` (expected <> tap KeyZ)

tap :: Keycode -> [KeyEvent]
tap k = [mkPress k,mkRelease k]

-- | Read-only desktop panel snapshots. Never queue individual key events.
module KMonad.App.Status (watch, snapshot, render, KeyLock(..)) where

import KMonad.Prelude
import KMonad.App.Types
import qualified KMonad.Model.Keymap as Km
import qualified KMonad.Model.Output as O
import qualified RIO.Text as T
import Data.Char (ord)
import Numeric (showHex)

data KeyLock = Off | Armed | Locked deriving Eq

-- A slow or disconnected reader must not stall the keyboard.
watch :: (Text -> IO ()) -> RIO AppEnv ()
watch emit = go Nothing `catchIO` \err ->
  logWarn $ "Status stream stopped: " <> displayShow err
  where
    go previous = do
      current <- sample
      when (previous /= Just current) $ liftIO $ emit (encode current)
      threadDelay 100000
      go (Just current)

data Sample = Sample (Text, [Text], [Text]) KeyLock Bool Int deriving Eq

encode :: Sample -> Text
encode (Sample layers lock recording offset) = render layers lock recording offset

snapshot :: RIO AppEnv Text
snapshot = encode <$> sample

sample :: RIO AppEnv Sample
sample = do
  layers <- view keymap >>= Km.layerStatus
  lock <- view lockState >>= readIORef <&> \case
    Nothing -> Off
    Just Nothing -> Armed
    Just (Just _) -> Locked
  recording <- view outputState >>= maybe (pure False) (fmap O.recording . readIORef)
  offset <- view termOffset >>= readIORef
  pure $ Sample layers lock recording offset

render :: (Text, [Text], [Text]) -> KeyLock -> Bool -> Int -> Text
render (base, layers, locks) lock recording offset =
  "{\"base\":" <> quote base <> ",\"layers\":" <> array layers
  <> ",\"lockedLayers\":" <> array locks <> ",\"keyLock\":" <> quote state
  <> ",\"recording\":" <> (if recording then "true" else "false")
  <> ",\"termOffset\":" <> tshow offset <> "}"
  where
    state = case lock of
      Off -> "off"
      Armed -> "armed"
      Locked -> "locked"
    array xs = "[" <> T.intercalate "," (map quote xs) <> "]"
    quote t = "\"" <> T.concatMap escape t <> "\""
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape c | c < ' ' = "\\u" <> T.justifyRight 4 '0' (pack (showHex (ord c) ""))
             | otherwise = T.singleton c

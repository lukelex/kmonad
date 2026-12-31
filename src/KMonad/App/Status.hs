-- | Read-only desktop panel snapshots. Never queue individual key events.
module KMonad.App.Status (watch, render, KeyLock(..)) where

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
      layers <- view keymap >>= Km.layerStatus
      lock <- view lockState >>= readIORef <&> \case
        Nothing -> Off
        Just Nothing -> Armed
        Just (Just _) -> Locked
      recording <- view outputState >>= maybe (pure False) (fmap O.recording . readIORef)
      let current = Just (layers, lock, recording)
      when (previous /= current) $ liftIO $ emit (render layers lock recording)
      threadDelay 100000
      go current

render :: (Text, [Text], [Text]) -> KeyLock -> Bool -> Text
render (base, layers, locks) lock recording =
  "{\"base\":" <> quote base <> ",\"layers\":" <> array layers
  <> ",\"lockedLayers\":" <> array locks <> ",\"keyLock\":" <> quote state
  <> ",\"recording\":" <> (if recording then "true" else "false") <> "}"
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

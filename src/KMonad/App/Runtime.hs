-- | Local control. Device reads and command preparation can block independently;
-- only the input loop mutates keyboard state.
module KMonad.App.Runtime
  ( Control(..), applications, Queue, multiplex, serve, withSettings ) where

import KMonad.Prelude
import KMonad.App.Types
import qualified KMonad.App.Status as Status
import KMonad.Model.Action (LayerOp(..))
import KMonad.Keyboard (LMap)
import KMonad.Model.Button (Button)
import KMonad.Model.EventSrc
import qualified KMonad.Model.Keymap as Km
import qualified KMonad.Util.LayerStack as L
import qualified RIO.File as File
import qualified RIO.HashSet as S
import qualified RIO.HashMap as H
import qualified RIO.Map as M
import qualified RIO.Text as T
import System.IO.Error (isDoesNotExistError)
import Text.Read (readMaybe)

data Control = Control
  { receive :: IO (Maybe Text)
  , respond :: Text -> IO ()
  , reload :: IO (LMap Button)
  , apps :: Map Text Text
  }

applications :: AppCfg -> [String] -> Either String (Map Text Text)
applications cfg = foldM add M.empty
  where
    add entries raw = case T.break (== '=') (pack raw) of
      (name,suffix)
        | not (T.null name), Just target <- T.stripPrefix "=" suffix
        , S.member target (cfg^.keymapCfg.L.maps), M.notMember name entries ->
            Right (M.insert name target entries)
      _ -> Left ("Expected a unique APP and an existing LAYER in --app-layer " <> raw)

type Queue = TMVar (IO ())

-- No synthetic keycodes. The operation runs between input events, including
-- when the keyboard is idle, after any pending dispatch replay.
multiplex :: MonadIO m => Queue -> EventSrc m -> EventSrc m
multiplex queue (EventSrc get post) = EventSrc
  (tryTakeTMVar queue >>= maybe (Right <$> get) (pure . Left))
  (either (\action -> liftIO action $> Nothing) post)

serve :: Control -> Queue -> RIO AppEnv ()
serve control queue = do
  go `catchIO` \err -> logWarn $ "Control stream stopped: " <> displayShow err
  km <- view keymap
  atomically $ putTMVar queue $ do
    Km.setFocus km Nothing
    Km.setMouse km Nothing
    writeIORef (km^.Km.counts) Nothing
  where
    go = liftIO (receive control) >>= mapM_ handleLine
    handleLine line = do
      -- Parse files on this thread. Never wait for the controller, filesystem
      -- or stdout from inside the input loop.
      result <- tryAny $ do
        action <- prepare control line
        reply <- newEmptyTMVarIO
        env <- ask
        let apply = tryAny (runRIO env action) >>= atomically . putTMVar reply
        atomically $ putTMVar queue apply
        atomically (takeTMVar reply) >>= either throwIO pure
      case result of
        Left err -> do
          logWarn $ "Command rejected: " <> displayShow err
          liftIO $ respond control "{\"ok\":false}"
        Right response -> liftIO $ respond control response
      go

prepare :: Control -> Text -> RIO AppEnv (RIO AppEnv Text)
prepare control line = do
  cfg <- view appCfg
  km <- view keymap
  let (verb,rest) = T.break (== ' ') (T.strip line)
      arg = T.strip rest
      named op = do
        unless (S.member arg (cfg^.keymapCfg.L.maps)) (throwString "Unknown layer")
        pure $ Km.layerOp km (op arg)
  change <- case verb of
    "status" | T.null arg -> pure (pure ())
    "base" -> named SetBaseLayer
    "toggle-lock" -> named (ToggleLock . Just)
    "focus" -> pure $ Km.setFocus km (M.lookup arg (apps control))
    "context" | T.null arg -> pure $ Km.setFocus km Nothing
              | S.member arg (cfg^.keymapCfg.L.maps) -> pure $ Km.setFocus km (Just arg)
    "mouse" | T.null arg -> pure $ Km.setMouse km Nothing
            | S.member arg (cfg^.keymapCfg.L.maps) -> pure $ Km.setMouse km (Just arg)
    "stats" | T.null arg -> pure (pure ())
            | arg == "on" -> pure $ writeIORef (km^.Km.counts) (Just H.empty)
            | arg == "off" -> pure $ writeIORef (km^.Km.counts) Nothing
    "term" | Just n <- readOffset arg -> pure $ view termOffset >>= flip writeIORef n
    "reload" | T.null arg -> do
      bindings <- liftIO (reload control)
      pure $ do
        ok <- Km.replaceBindings km bindings
        unless ok $ throwString "Restart required for changed layer names"
    _ -> throwString "Invalid runtime command or argument"
  pure $ do
    change
    status <- Status.snapshot
    extra <- if verb == "stats" && T.null arg then do
      previous <- readIORef (km^.Km.counts)
      unless (isJust previous) $ throwString "Statistics disabled"
      writeIORef (km^.Km.counts) (Just H.empty)
      let fields = ["\"" <> tshow k <> "\":" <> tshow n
                   | (k,n) <- maybe [] H.toList previous]
      pure $ ",\"presses\":{" <> T.intercalate "," fields <> "}"
    else pure ""
    pure $ "{\"ok\":true,\"status\":" <> status <> extra <> "}"

readOffset :: Text -> Maybe Int
readOffset t = do
  n <- readMaybe (unpack t) :: Maybe Integer
  guard (abs n <= 60000)
  pure (fromInteger n)

-- Only durable user preferences belong here. Never save a physical hold,
-- temporary overlay, focused application or recording.
withSettings :: FilePath -> RIO AppEnv a -> RIO AppEnv a
withSettings path run = do
  km <- view keymap
  cfg <- view appCfg
  ref <- view termOffset
  saved <- (Just <$> readFileUtf8 path) `catchIO` \err ->
    if isDoesNotExistError err then pure Nothing else throwIO err
  restored <- for saved $ \text -> case T.lines text of
    ["kmonad-state-v1",name,value]
      | Just base <- readMaybe (unpack name), Just n <- readOffset value -> do
          if S.member base (cfg^.keymapCfg.L.maps)
            then Km.layerOp km (SetBaseLayer base)
            else logWarn "Saved base layer is unavailable; using the configured base"
          writeIORef ref n
          pure (base,n)
    _ -> throwString "Invalid KMonad state file; refusing to overwrite it"
  previous <- newIORef restored
  let save = do
        base <- Km.baseLayer km
        n <- readIORef ref
        old <- readIORef previous
        when (Just (base,n) /= old) $ do
          let bytes = encodeUtf8 (unlines ["kmonad-state-v1", tshow base, tshow n])
          File.writeBinaryFileAtomic path bytes
          writeIORef previous (Just (base,n))
      report err = logWarn $ "Cannot save keyboard settings: " <> displayShow err
      writer = forever $ do
        threadDelay 250000
        save `catchIO` \err -> report err >> threadDelay 5000000
  save
  withAsync writer (const run) `finally` (save `catchIO` report)

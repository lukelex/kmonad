{-# LANGUAGE CPP #-}
module KMonad.RuntimeSpec (spec) where

import KMonad.Prelude hiding (has)
import KMonad.App.Main (runRuntime)
import KMonad.App.Runtime (Control(..), applications)
import KMonad.App.Types
import KMonad.Args (getCmd,loadRuntime)
import KMonad.Keyboard
import qualified Data.Text as T
import RIO.FilePath ((</>))
import System.Environment (withArgs)
import Data.List (isInfixOf)
import Test.Hspec

layout :: Text -> Text
layout button = unlines
#ifdef linux_HOST_OS
  [ "(defcfg input (device-file \"unused\") output (uinput-sink \"test\") fallthrough false)"
#elif defined(mingw32_HOST_OS)
  [ "(defcfg input (low-level-hook) output (send-event-sink) fallthrough false)"
#else
  [ "(defcfg input (iokit-name) output (kext) fallthrough false)"
#endif
  , "(defsrc a b)"
  , "(defalias x " <> button <> ")"
  , "(deflayer base @x b)"
  , "(deflayer editor y _)"
  , "(deflayer nav z _)"
  ]

-- Each command waits for its reply and each key waits for its actual output.
-- No sleeps or keyboard hardware are needed to establish event ordering.
session :: FilePath -> Maybe FilePath -> ((Text -> IO Text) -> (KeyEvent -> KeyEvent -> IO ()) -> IO ()) -> IO ()
session file state test = do
  command <- newEmptyTMVarIO
  reply <- newEmptyTMVarIO
  input <- newEmptyTMVarIO
  output <- newEmptyTMVarIO
  let send channel x = atomically (putTMVar channel x)
      takeOne channel = atomically (takeTMVar channel)
      request line = send command line >> takeOne reply
      key event expected = do
        -- Model a backend that sends repeats until the real release.
        when (event == mkRelease KeyA) $ send input (mkPress KeyA)
        send input event
        takeOne output `shouldReturn` expected
      logger = mempty :: LogFunc
  cmd <- withArgs [file,"--start-delay","0","--control"] getCmd
  result <- timeout 3000000 $ runRIO logger $ do
    (cfg,load) <- loadRuntime cmd
    source <- mkKeySource (pure ()) pure (const (takeOne input))
    sink <- mkKeySink (pure ()) pure (const (send output))
    rules <- either throwString pure (applications cfg ["code=editor"])
    let ctl = Control (Just <$> takeOne command) (send reply) (runRIO logger load) rules
        app = cfg { _keySourceDev = source, _keySinkDev = sink }
    race (runRuntime (Just ctl) Nothing state app) (liftIO (test request key))
  result `shouldBe` Just (Right ())

spec :: Spec
spec = around (withSystemTempDirectory "kmonad-runtime") $ do
  let rejected = "{\"ok\":false}"
      ok cmd = cmd >>= (`shouldSatisfy` T.isPrefixOf "{\"ok\":true,")
      has cmd field = cmd >>= (`shouldSatisfy` T.isInfixOf field)
  it "releases the old binding across a reload and keeps the new map on failed reloads" $ \dir -> do
    let path = dir </> "keyboard.kbd"
    writeFileUtf8 path (layout "x")
    session path Nothing $ \cmd key -> do
      key (mkPress KeyA) (mkPress KeyX)
      writeFileUtf8 path (layout "c")
      ok (cmd "reload")
      key (mkRelease KeyA) (mkRelease KeyX)
      for_ ["(",layout "(repeat-key)",layout "(mouse-move left)",T.replace "false" "true" (layout "d"),
            T.replace "nav" "other" (layout "d")] $ \bad -> do
        writeFileUtf8 path bad
        cmd "reload" `shouldReturn` rejected
        key (mkPress KeyA) (mkPress KeyC)
        key (mkRelease KeyA) (mkRelease KeyC)
  it "returns to focus on a transparent mouse key and drains opt-in counts" $ \dir -> do
    let path = dir </> "keyboard.kbd"
    writeFileUtf8 path (layout "x")
    session path Nothing $ \cmd key -> do
      ok (cmd "focus code")
      cmd "mouse missing" `shouldReturn` rejected
      has (cmd "mouse nav") "\"layers\":[\"nav\",\"editor\"]"
      cmd "stats" `shouldReturn` rejected
      ok (cmd "stats on")
      has (cmd "stats") "\"presses\":{}"
      key (mkPress KeyA) (mkPress KeyZ)
      key (mkRelease KeyA) (mkRelease KeyZ)
      has (cmd "stats") "\"presses\":{\"KeyA\":1}"
      ok (cmd "stats off")
      key (mkPress KeyB) (mkPress KeyB)
      key (mkRelease KeyB) (mkRelease KeyB)
      has (cmd "status") "\"layers\":[\"editor\"]"
      cmd "stats" `shouldReturn` rejected
  it "applies focus below explicit locks and falls through transparent keys" $ \dir -> do
    let path = dir </> "keyboard.kbd"
    writeFileUtf8 path (layout "x")
    session path Nothing $ \cmd key -> do
      has (cmd "focus code") "\"layers\":[\"editor\"]"
      key (mkPress KeyB) (mkPress KeyB)
      key (mkRelease KeyB) (mkRelease KeyB)
      key (mkPress KeyA) (mkPress KeyY)
      has (cmd "toggle-lock nav") "\"layers\":[\"nav\",\"editor\"]"
      ok (cmd "focus other")
      key (mkRelease KeyA) (mkRelease KeyY)
      key (mkPress KeyA) (mkPress KeyZ)
      key (mkRelease KeyA) (mkRelease KeyZ)
      has (cmd "toggle-lock nav") "\"layers\":[]"
      for_ ["base missing","toggle-lock missing","term 60001","exec x","status other"] $ \line ->
        cmd line `shouldReturn` rejected
  it "restores only the base and term after restart" $ \dir -> do
    let path = dir </> "keyboard.kbd"
        state = dir </> "settings"
    writeFileUtf8 path (layout "x")
    session path (Just state) $ \cmd _ -> do
      ok (cmd "base nav")
      ok (cmd "term -15")
      ok (cmd "focus code")
      ok (cmd "toggle-lock base")
    session path (Just state) $ \cmd key -> do
      has (cmd "status") "\"base\":\"nav\",\"layers\":[]"
      has (cmd "status\r") "\"termOffset\":-15"
      key (mkPress KeyA) (mkPress KeyZ)
      key (mkRelease KeyA) (mkRelease KeyZ)
  it "refuses to overwrite unrelated files" $ \dir -> do
    let path = dir </> "keyboard.kbd"
    writeFileUtf8 path (layout "x")
    session path (Just path) (\cmd _ -> ok (cmd "status")) `shouldThrow`
      (\(SomeException e) -> "Invalid KMonad state file" `isInfixOf` displayException e)
    readFileUtf8 path `shouldReturn` layout "x"

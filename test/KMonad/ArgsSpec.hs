module KMonad.ArgsSpec (spec) where

import KMonad.Args.Joiner (joinConfigIO)
import KMonad.App.Main (runApp, runAppWithStatus)
import qualified KMonad.App.Status as Status
import qualified KMonad.Model.Keymap as Km
import KMonad.Model.Action (LayerOp(..))
import qualified KMonad.Model.OneShot as Shot
import KMonad.App.Types (AppCfg(..))
import KMonad.Keyboard
import KMonad.Model.Output (defaultWord)
import qualified KMonad.Util.LayerStack as L
import KMonad.Args.Parser (loadTokens, parseTokens)
import KMonad.Parsing (ParseError)
import qualified RIO.Text as T
import KMonad.Args.Types
import KMonad.Prelude hiding (elements)
import System.Info (os)
import Data.List (isPrefixOf)
import KMonad.Test.Config

import Test.Hspec
import Test.QuickCheck (elements,forAll,listOf,property)

desktopSelectors :: Spec
desktopSelectors = describe "desktop input selectors" $ do
  it "preserves leading zeroes and quoted characters in serials" $
    parseTokens "(defcfg input (iokit-serial 123 65535 \"001\\\"A\"))"
      `shouldBe` Right [KDefCfg [SIToken (KIOKitSerial 123 65535 "001\"A")]]

  it "rejects invalid selectors instead of wrapping or widening them" $
    for_ [ "iokit-registry-id 0", "iokit-registry-id 18446744073709551617"
         , "iokit-serial 65536 1 \"a\"", "iokit-serial 1 -1 \"a\""
         , "iokit-serial 1 2 \"\"", "iokit-serial 1 2 \"a\\NULb\""
         , "iokit-serial 1 2", "iokit-serial 1 2 \"a\" 3"
         ] $ \s -> case parseTokens ("(defcfg input (" <> s <> "))") of
           Left _ -> pure ()
           Right result -> expectationFailure $ "accepted " <> show result

  it "preserves the full registry ID and Unicode serial" $ do
    parseTokens "(defcfg input (iokit-registry-id 18446744073709551615))"
      `shouldBe` Right [KDefCfg [SIToken (KIOKitRegistryID maxBound)]]
    parseTokens "(defcfg input (iokit-serial 0 0 \"É 00\\\\x\"))"
      `shouldBe` Right [KDefCfg [SIToken (KIOKitSerial 0 0 "É 00\\x")]]

  it "does not interpret arguments to the Windows global hook as selectors" $
    case parseTokens "(defcfg input (low-level-hook 1))" of
      Left _ -> pure ()
      Right result -> expectationFailure $ "accepted " <> show result

  for_ [ ("darwin", "(iokit-name)", "(kext)")
       , ("darwin", "(iokit-name \"Model\")", "(kext)")
       , ("darwin", "(iokit-registry-id 123456)", "(kext)")
       , ("darwin", "(iokit-serial 123 456 \"001A\")", "(kext)")
       , ("mingw32", "(low-level-hook)", "(send-event-sink)")
       , ("linux", "(device-file \"/no/such/device\")", "(uinput-sink \"Test\")")
       ] $ \(platform, source, sink) ->
    it ("joins only on the native OS without opening " <> unpack source) $ do
      let config = "(defcfg input " <> source <> " output " <> sink <>
                   ")(defsrc a lsft)(deflayer base b lsft)"
      case parseTokens config of
        Left err -> expectationFailure $ show err
        Right tokens -> do
          let dryRun = runRIO (mempty :: LogFunc) $ do
                cfg <- joinConfigIO tokens
                liftIO $ do
                  void $ _snk cfg mempty
                  void $ _src cfg mempty
          if platform == os then dryRun
          else dryRun `shouldThrow` (\err ->
            "Not available under this OS" `isPrefixOf` show (err :: SomeException))

spec :: Spec
spec = do
  desktopSelectors
  describe "configuration files" $ do
    it "loads UTF-8 strings and skips comments" $
      withConfigFile ";; greeting\n(defalias hi (text \"hé\"))" $ \path -> do
        tokens <- runRIO () (loadTokens path)
        Right tokens `shouldBe` parseTokens "(defalias hi (text \"h\\233\"))"
    it "reports the failing line and the unknown compose name" $
      withConfigFile "(defsrc a)\n(deflayer base (unicode nosuchname))" $ \path ->
        runRIO () (loadTokens path) `shouldThrow` \e ->
          let err = tshow (e :: ParseError)
          in all (`T.isInfixOf` err) ["Parse error at 2:", "Unknown Unicode compose name: nosuchname"]
  describe "source validation" $ do
    let load text = runRIO (mempty :: LogFunc) $ do
          blocks <- either (throwString . show) pure (parseTokens text)
          joinConfigIO (cfg:blocks)
    it "distinguishes a missing block from a missing default source" $ do
      load "(deflayer base a)" `shouldThrow` message "Missing at least 1 block of type: defsrc"
      load "(defsrc a)" `shouldThrow` message "Missing at least 1 block of type: deflayer"
      load "(defsrc :name pad a) (deflayer base a)"
        `shouldThrow` message "Reference to non-existent default source"
    it "rejects duplicate source names independently of the positions they declare" $ do
      load "(defsrc a) (defsrc b) (deflayer base a)" `shouldThrow` message "Multiple default sources"
      load "(defsrc :name pad a) (defsrc :name pad b) (deflayer base :source pad a)"
        `shouldThrow` message "Multiple sources of the same name: pad"
    it "detects duplicate keys after resolving aliases and identifies the source" $ do
      let duplicate name = load ("(defalias first @second second a) (defsrc " <> name <>
                                 "a @first) (deflayer base a b)")
      duplicate "" `shouldThrow` message "Keycodes appear multiple times in default source:  KeyA"
      duplicate ":name pad " `shouldThrow` message "Keycodes appear multiple times in source `pad`: KeyA"
    it "reports the resolved action when an alias is not a source key" $
      load "(defsrc @r) (defalias r (repeat-key)) (deflayer base a)"
        `shouldThrow` message "Encountered non keycode button in 'defsrc': KRepeat"
    it "rejects self-pairs and overlapping position swaps" $
      forM_ ["(a a)", "(a b) (c b)"] $ \pairs ->
        load ("(defsrc a) (deflayer base (swap-hands " <> pairs <> "))")
          `shouldThrow` message "swap-hands requires disjoint position pairs"
  describe "panel status" $ do
    it "reports a held layer and its release even when the release hook consumes the event" $ do
      c <- build [layer "base" (KLayerToggle "nav"), layer "nav" KTrans]
      input <- newEmptyTMVarIO
      updates <- newEmptyTMVarIO
      result <- timeout 2000000 $ runRIO (mempty :: LogFunc) $ do
        source <- mkKeySource (pure ()) pure (const (atomically $ takeTMVar input))
        sink <- mkKeySink (pure ()) pure (\() _ -> pure ())
        let app = AppCfg sink source (_km c) (_fstL c) False False 0 Nothing (_combos c)
                    (_needsHistory c) (_overridePlan c) (_needsFlow c) (_needsQuickTap c)
                    (_needsSwap c) (_needsKeyLock c) (_needsLeader c) (_layerRules c)
                    (_needsOneShot c) (_corrections c) (_repeatIgnore c)
            next = atomically $ takeTMVar updates
            send = atomically . putTMVar input
        race (runAppWithStatus (atomically . putTMVar updates) app) $ do
          initial <- next
          send (mkPress KeyA)
          active <- next
          send (mkRelease KeyA)
          final <- next
          pure [initial,active,final]
      let snapshot names = Status.render ("base",names,[]) Status.Off False 0
      result `shouldBe` Just (Right (map snapshot [[],["nav"],[]]))
    it "keeps Unicode and escapes layer names on one JSON line" $
      Status.render ("é\n",["a\"b","\\"],["\\"]) Status.Armed True (-5) `shouldBe`
        "{\"base\":\"é\\u000a\",\"layers\":[\"a\\\"b\",\"\\\\\"],\"lockedLayers\":[\"\\\\\"],\"keyLock\":\"armed\",\"recording\":true,\"termOffset\":-5}"
    it "reports overlays in priority order without consuming one-shots" $ do
      c <- build [layer "base" KBlock, layer "nav" KBlock, layer "fn" KBlock]
      runContT (Km.mkKeymapWithRules (_layerRules c) True (_fstL c) (_km c)) $ \km -> do
        let apply = runRIO (mempty :: LogFunc) . Km.layerOp km
            target = Shot.Layer "fn"
            tap = apply (ChangeShot (Shot.Down target)) >> apply (ChangeShot (Shot.Up target 0))
        Km.layerStatus km `shouldReturn` ("base",[],[])
        apply (ToggleLock (Just "nav"))
        tap
        Km.layerStatus km `shouldReturn` ("base",["fn","nav"],["nav"])
        tap
        Km.layerStatus km `shouldReturn` ("base",["fn","nav"],["fn","nav"])
        apply (ToggleLock (Just "nav"))
        Km.layerStatus km `shouldReturn` ("base",["fn"],["fn"])
  describe "text" $ do
    it "maps literal and decimal-escaped character sequences to identical buttons" $ property $
      forAll (listOf (elements ([' '..'~'] <> "\n\téÉ€"))) $ \s -> do
        let quote '"' = "\\\""
            quote '\\' = "\\\\"
            quote '\n' = "\\n"
            quote '\t' = "\\t"
            quote c = [c]
            escaped c = '\\' : show (fromEnum c)
            parse body = parseTokens ("(defalias t (text \"" <> pack body <> "\"))")
            actual = parse (concatMap quote s)
        actual `shouldSatisfy` isRight
        actual `shouldBe` parse (concatMap escaped s)
    it "uses explicit layout mappings for otherwise unsupported characters" $ do
      parseTokens "(defalias t (text \"\\1\"))" `shouldSatisfy` isLeft
      parseTokens "(defalias t (text \"\\1\" :layout ((\"\\1\" a))))"
        `shouldBe` Right [KDefAlias [("t",KText [KEmit KeyA] Nothing)]]
    it "preserves text across escapes, Unicode and punctuation" $
      parseTokens "(defalias t (text \"ab\\\"é\\\\X\\n!\"))"
        `shouldBe` parseTokens "(defalias t (text \"\\97\\98\\34\\233\\92\\88\\10\\33\"))"
    it "rejects an invalid escape after ordinary text" $
      parseTokens "(defalias t (text \"abc\\q\"))" `shouldSatisfy` isLeft
    it "accepts printable ASCII, escapes and compose characters" $
      parseTokens ("(defalias t (text " <> pack (show ([' '..'~'] <> "\n\té")) <> " :delay 5))")
        `shouldSatisfy` isRight
    it "rejects ambiguous layouts and invalid delays" $
      forM_ [":layout ((\"ab\" a))",":layout ((\"x\" a) (\"x\" b))",":delay 60001"] $ \options ->
        parseTokens ("(defalias t (text \"x\" " <> options <> "))") `shouldSatisfy` isLeft
  describe "named Unicode compose sequences" $ do
    it "resolves case-sensitive names to the same sequences as literals" $ do
      let names = parseTokens "(deflayer base (unicode eacute) (unicode Eacute) (unicode EuroSign))"
      names `shouldSatisfy` isRight
      names `shouldBe` parseTokens "(deflayer base é É €)"
    it "accepts quoted names with spaces" $
      parseTokens "(defalias yay (unicode \"Man with arms raised\"))" `shouldSatisfy` isRight
    it "rejects unknown names" $
      parseTokens "(defalias euro (unicode eurosign))" `shouldSatisfy` isLeft
  describe "caps-word" $ do
    it "defaults to five seconds and allows an explicit zero timeout" $
      parseTokens "(defalias a (caps-word) b (caps-word :timeout 0))"
        `shouldBe` Right [KDefAlias [("a",KCapsWord (defaultWord 5000)),("b",KCapsWord (defaultWord 0))]]
    it "rejects conflicting and modifier policies" $
      forM_ [":continue (a) :shift (a)",":shift (lctl)"] $ \opts ->
        parseTokens ("(defalias a (caps-word " <> opts <> "))") `shouldSatisfy` isLeft
    it "rejects invalid and overflowing timeouts" $
      forM_ ["-1","18446744073709551616","foo"] $ \ms ->
        parseTokens ("(defalias a (caps-word :timeout " <> ms <> "))") `shouldSatisfy` isLeft
  describe "repeat" $ do
    it "rejects competing history filters even when they have disjoint keys" $
      build [layer "base" KRepeat,KDefRepeat [KeyA],KDefRepeat [KeyB]]
        `shouldThrow` message "Encountered duplicate block of type: defrepeat"
    it "skips history for ordinary keymaps" $
      (_needsHistory <$> build [layer "base" (KEmit KeyX)]) `shouldReturn` False
    it "rejects duplicate and modifier members of alternate pairs" $
      forM_ [[(KeyA,KeyA)],[(KeyA,KeyB),(KeyB,KeyC)],[(KeyA,KeyLeftCtrl)]] $ \pairs ->
        build [layer "base" (KAlternateRepeat pairs)]
          `shouldThrow` message "alternate-repeat pairs require distinct, non-modifier keys"
  it "finds features in leader targets and optional quick-tap branches" $ do
    let target = KQuickTap 100 200 (KEmit KeyA) (KEmit KeyB)
                   (Just (KFlowTap 50 (KOneShotMod KeyLeftCtrl 500)))
    c <- build [layer "base" (KLeader 500 [([KeyB],target)])]
    [_needsLeader c,_needsQuickTap c,_needsFlow c,_needsOneShot c] `shouldBe` replicate 4 True
    isJust (_overridePlan c) `shouldBe` True
  describe "defcombo" $ do
    let load text = runRIO (mempty :: LogFunc) $ do
          blocks <- either (throwString . show) pure (parseTokens text)
          joinConfigIO ([cfg,KDefSrc (DefSrc Nothing [KEmit KeyJ,KEmit KeyK]),
            KDefLayer (DefLayer "base" [LButton KBlock,LButton KBlock])] <> blocks)
    it "joins scoped aliases and nested actions" $
      (isJust . _combos <$> load "(defcombo 40 :layer base (j k) @x) (defalias x (tap-hold 100 esc lctl))")
        `shouldReturn` True
    it "collects runtime features from both a combo and its forward alias" $ do
      c <- load ("(defcombo 40 (j k) (tap-hold 100 @x (key-lock))) " <>
                 "(defalias x (tap-macro (repeat-key) (magic-swap lctl lalt)))")
      _needsKeyLock c `shouldBe` True
      _needsHistory c `shouldBe` True
      isJust (_overridePlan c) `shouldBe` True
      _needsOneShot c `shouldBe` False
    it "validates source membership, scope, term and duplicate rules" $ do
      load "(defcombo 40 (j a) esc)" `shouldThrow` message "Invalid defcombo: member missing from defsrc"
      load "(defcombo 40 :layer nav (j k) esc)" `shouldThrow` message "Reference to non-existent layer: nav"
      load "(defcombo 0 (j k) esc)" `shouldThrow` message "Invalid defcombo: term must be 1 to 60000 ms"
      load "(defcombo 40 (j k) esc (k j) tab)" `shouldThrow` message "Invalid defcombo: Duplicate combo"
    it "rejects inconsistent windows and transparent outputs" $ do
      load "(defcombo 40 (j k) esc) (defcombo 50 :layer base (j k) tab)"
        `shouldThrow` message "Invalid defcombo: all blocks must use the same term"
      load "(defcombo 40 (j k) _)"
        `shouldThrow` message "Encountered 'Transparent' outside of top-level layer"
    it "checks empty member lists supplied directly by library callers" $
      build [layer "base" KBlock, KDefCombo 40 Nothing [(([],False,Nothing,Nothing,Nothing),KBlock)]]
        `shouldThrow` message "Invalid defcombo: empty combo"
  it "parses a macOS registry-ID selector" $
    parseTokens "(defcfg input (iokit-registry-id 42))"
      `shouldBe` Right [KDefCfg [SIToken (KIOKitRegistryID 42)]]

  describe "configuration settings" $ do
    let load blocks = runRIO (mempty :: LogFunc) $ joinConfigIO
          (blocks <> [KDefSrc (DefSrc Nothing [KEmit KeyA]), layer "base" KBlock])
        configured extra = load [cfg & _KDefCfg %~ (<> extra)]
        values c = (_flt c, _allow c, _ksd c)
    it "reports missing or duplicate defcfg before checking settings" $ do
      load [] `shouldThrow` message "Missing at least 1 block of type: defcfg"
      load [KDefCfg [],cfg] `shouldThrow` message "Encountered duplicate block of type: defcfg"
    it "checks required input before output" $
      load [KDefCfg []] `shouldThrow` message "Missing setting in 'defcfg': input"
    it "retains defaults and distinguishes zero from an omitted key delay" $ do
      values <$> configured [] `shouldReturn` (False,False,Just 1)
      values <$> configured [SFallThrough True,SAllowCmd True,SKeySeqDelay 0]
        `shouldReturn` (True,True,Nothing)
      values <$> configured [SKeySeqDelay 7] `shouldReturn` (False,False,Just 7)
    it "checks overrides before duplicate optional settings" $ do
      let duplicates = [SFallThrough False,SFallThrough True]
      configured duplicates `shouldThrow` message "Duplicate setting in 'defcfg': fallthrough"
      configured (duplicates <> [SCmpSeq KTrans])
        `shouldThrow` message "Encountered invalid button as Compose key"

  describe "joining layers" $ do
    let named n = layer n (KEmit KeyA)
        custom settings = KDefLayer (DefLayer "base" settings)
        src = KDefSrc (DefSrc (Just "other") [KBlock, KEmit KeyB])
        selected b = custom [LSrcName "other", LButton b, LButton (KEmit KeyA)]
    it "checks the source length before validating bindings" $ do
      build [custom [LButton (KLayerToggle "missing"), LButton KBlock]]
        `shouldThrow` message "Mismatch between length of 'defsrc' and deflayer <base>\nSource length: 1\nLayer length: 2"
      build [custom []]
        `shouldThrow` message "Mismatch between length of 'defsrc' and deflayer <base>\nSource length: 1\nLayer length: 0"
    it "checks source selection before length" $
      build [custom [LSrcName "missing"]]
        `shouldThrow` message "Reference to non-existent source: missing"
    it "binds only the named source's non-blocked positions" $ do
      c <- build [src, selected (KEmit KeyC)]
      isJust (_km c ^? L.inLayer "base" KeyB) `shouldBe` True
      isJust (_km c ^? L.inLayer "base" KeyA) `shouldBe` False
    it "validates buttons even at blocked source positions" $
      build [src, selected (KLayerToggle "missing")]
        `shouldThrow` message "Reference to non-existent layer: missing"
    it "omits transparent bindings" $ do
      c <- build [layer "base" KTrans]
      isJust (_km c ^? L.inLayer "base" KeyA) `shouldBe` False
    it "applies the layer's implicit-around override" $
      build [custom [LImplArnd IADisabled, LButton (KAroundImplicit KBlock KBlock)]]
        `shouldThrow` message "Implicit around via `A` or `S-a` are disabled in your config"
    forM_ [(LSrcName "other", "source"), (LImplArnd IADisabled, "implicit-around")] $ \(s, name) ->
      it ("rejects duplicate " <> name) $
        build [custom [s,s]] `shouldThrow` message ("Duplicate setting in 'deflayer 'base': " <> name)
    let nested = message "Encountered 'Transparent' outside of top-level layer"
    forM_ [KTapNext, KTapNextRelease, KTapNextPress, KAround, KAroundOnly,
           KAroundWhenAlone, KBeforeAfterNext, KTapHold 20, KAroundNextTimeout 20] $ \make ->
      it ("validates both arguments of " <> show (make KBlock KBlock)) $ do
        build [layer "base" (make KTrans KBlock)] `shouldThrow` nested
        build [layer "base" (make KBlock KTrans)] `shouldThrow` nested
    forM_ [KTapHoldNext, KTapHoldNextRelease, KTapHoldNextPress] $ \make ->
      it ("validates optional timeout bindings of " <> show (make 20 KBlock KBlock Nothing)) $ do
        build [layer "base" (make 20 KBlock KBlock (Just KTrans))] `shouldThrow` nested
        (_fstL <$> build [layer "base" (make 20 KBlock KBlock Nothing)]) `shouldReturn` "base"
    forM_ [True, False] $ \fallthrough ->
      it ("pairs releases across layer changes with fallthrough " <> show fallthrough) $ do
        let bindings n buttons = KDefLayer (DefLayer n (map LButton buttons))
        c <- runRIO (mempty :: LogFunc) $ joinConfigIO
          [cfg, KDefSrc (DefSrc Nothing (map KEmit [KeyA,KeyB,KeyC])),
           bindings "base" [KEmit KeyX, KLayerToggle "nav", KEmit KeyZ],
           bindings "nav" [KEmit KeyY, KTrans, KTrans]]
        let tap k = [mkPress k, mkRelease k]
        input <- newIORef ([mkPress KeyA, mkPress KeyA, mkPress KeyB, mkRelease KeyA]
                           <> tap KeyA <> [mkRelease KeyB] <> tap KeyD <> tap KeyC)
        output <- newIORef []
        done <- newEmptyTMVarIO
        result <- timeout 2000000 $ runRIO (mempty :: LogFunc) $ do
          source <- mkKeySource (pure ()) pure $ \() -> readIORef input >>= \case
            [] -> atomically retrySTM
            e:es -> writeIORef input es $> e
          sink <- mkKeySink (pure ()) pure $ \() e -> do
            modifyIORef' output (e:)
            when (e == mkRelease KeyZ) $ atomically $ putTMVar done ()
          let app = AppCfg sink source (_km c) (_fstL c) fallthrough False 0 Nothing (_combos c) (_needsHistory c) (_overridePlan c) (_needsFlow c) (_needsQuickTap c) (_needsSwap c) (_needsKeyLock c) (_needsLeader c) (_layerRules c) (_needsOneShot c) (_corrections c)
                           (_repeatIgnore c)
          race (runApp app) (atomically $ takeTMVar done)
        result `shouldBe` Just (Right ())
        reverse <$> readIORef output `shouldReturn`
          (tap KeyX <> tap KeyY <> (if fallthrough then tap KeyD else []) <> tap KeyZ)
    it "allows forward references and keeps the first layer as base" $
      (_fstL <$> build [layer "z" (KLayerToggle "a"), named "a"]) `shouldReturn` "z"
    it "reports the first duplicate before resolving references" $
      build [layer "z" (KLayerSwitch "missing"), named "a", named "z", named "a"]
        `shouldThrow` message "Multiple layers of the same name: z"
    forM_ [KLayerToggle, KLayerSwitch, KLayerAdd, KLayerRem, KLayerDelay 10, KLayerNext] $ \ref ->
      it ("rejects " <> show (ref "missing")) $
        build [layer "base" (ref "missing")]
          `shouldThrow` message "Reference to non-existent layer: missing"

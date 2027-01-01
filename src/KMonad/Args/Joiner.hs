{-# LANGUAGE CPP #-}
{-|
Module      : KMonad.Args.Joiner
Description : The code that turns tokens into a DaemonCfg
Copyright   : (c) David Janssen, 2019
License     : MIT

Maintainer  : janssen.dhj@gmail.com
Stability   : experimental
Portability : non-portable (MPTC with FD, FFI to Linux-only c-code)

We perform configuration parsing in 2 steps:
- 1. We turn the text-file into a token representation
- 2. We check the tokens and turn them into an AppCfg

This module covers step 2.

NOTE: This is where we make a distinction between operating systems.

-}
module KMonad.Args.Joiner
  ( joinConfigIO
  , joinConfig
  )
where

import KMonad.Prelude
import qualified KMonad.Model.Combo as Combo
import qualified KMonad.Model.LayerRules as Rules
import qualified KMonad.Model.Output as O
import qualified KMonad.Model.DynamicMacro as Macro
import qualified KMonad.Model.Autocorrect as AC
import qualified KMonad.Model.OneShot as Shot
import qualified KMonad.Model.Override as Override
import qualified RIO.Map as Map
import qualified RIO.Set as Set
import KMonad.Util

import KMonad.Args.Types

import KMonad.Model.Action
import KMonad.Model.Button
import KMonad.Keyboard
import KMonad.Keyboard.IO
import KMonad.Keyboard.IO.Pointer (nativePointer)
import qualified KMonad.Model.Pointer as P

#ifdef linux_HOST_OS
import KMonad.Keyboard.IO.Linux.DeviceSource
import KMonad.Keyboard.IO.Linux.UinputSink
#endif

#ifdef mingw32_HOST_OS
import KMonad.Keyboard.IO.Windows.LowLevelHookSource
import KMonad.Keyboard.IO.Windows.SendEventSink
#endif

#ifdef darwin_HOST_OS
import KMonad.Keyboard.IO.Mac.IOKitSource
import KMonad.Keyboard.IO.Mac.KextSink
#endif

import Control.Monad.Except

import RIO.List (intersperse, find)
import qualified KMonad.Util.LayerStack  as L
import qualified RIO.NonEmpty     as NE
import qualified RIO.HashMap      as M
import qualified RIO.HashSet      as S
import qualified RIO.Text         as T

--------------------------------------------------------------------------------
-- $err

-- | All the things that can go wrong with a joining attempt
data JoinError
  = DuplicateBlock   Text
  | MissingBlock     Text
  | DuplicateAlias   Text
  | CyclicAlias      Text
  | DuplicateLayer   Text
  | DuplicateSource  (Maybe Text)
  | DuplicateKeyInSource (Maybe Text) [Keycode]
  | MissingAlias     Text
  | MissingLayer     Text
  | MissingSource    (Maybe Text)
  | MissingSetting   Text
  | DuplicateSetting Text
  | DuplicateLayerSetting Text Text
  | InvalidOS        Text
  | ImplArndDisabled
  | NestedTrans
  | InvalidComposeKey
  | LengthMismatch   Text Int Int
  | NotAKeycode      DefButton
  | InvalidCombo Text
  | InvalidLeader Text
  | InvalidTri Text
  | InvalidAutocorrect Text
  | InvalidSwap
  | InvalidAlternate
  | InvalidAutoShift
  | InvalidOneShotMod
  | InvalidOverride Text
  | InvalidHands Text

instance Show JoinError where
  show e = case e of
    InvalidCombo msg -> "Invalid defcombo: " <> T.unpack msg
    InvalidLeader msg -> "Invalid leader: " <> T.unpack msg
    InvalidTri msg -> "Invalid deftri: " <> T.unpack msg
    InvalidAutocorrect msg -> "Invalid defautocorrect: " <> T.unpack msg
    InvalidSwap -> "swap-hands requires disjoint position pairs"
    InvalidAlternate -> "alternate-repeat pairs require distinct, non-modifier keys"
    InvalidAutoShift -> "auto-shift requires a positive timeout and a non-modifier key"
    InvalidOneShotMod -> "one-shot-mod requires a modifier key"
    InvalidOverride msg -> "Invalid defoverride: " <> T.unpack msg
    InvalidHands msg -> "Invalid defhands: " <> T.unpack msg
    DuplicateBlock    t   -> "Encountered duplicate block of type: " <> T.unpack t
    MissingBlock      t   -> "Missing at least 1 block of type: "    <> T.unpack t
    DuplicateAlias    t   -> "Multiple aliases of the same name: "   <> T.unpack t
    CyclicAlias       t   -> "Aliases references itself in a loop: " <> T.unpack t
    DuplicateLayer    t   -> "Multiple layers of the same name: "    <> T.unpack t
    DuplicateSource   t   -> case t of
      Just t  -> "Multiple sources of the same name: " <> T.unpack t
      Nothing -> "Multiple default sources"
    DuplicateKeyInSource   t ks   -> case t of
      Just t  -> "Keycodes appear multiple times in source `" <> T.unpack t <> "`:" <> ((' ' :) . show =<< ks)
      Nothing -> "Keycodes appear multiple times in default source: " <> ((' ' :) . show =<< ks)
    MissingAlias      t   -> "Reference to non-existent alias: "     <> T.unpack t
    MissingLayer      t   -> "Reference to non-existent layer: "     <> T.unpack t
    MissingSource     t   -> case t of
      Just t  -> "Reference to non-existent source: " <> T.unpack t
      Nothing -> "Reference to non-existent default source"
    MissingSetting    t   -> "Missing setting in 'defcfg': "         <> T.unpack t
    DuplicateSetting  t   -> "Duplicate setting in 'defcfg': "       <> T.unpack t
    DuplicateLayerSetting t s -> "Duplicate setting in 'deflayer '"  <> T.unpack t <> "': " <> T.unpack s
    InvalidOS         t   -> "Not available under this OS: "         <> T.unpack t
    ImplArndDisabled      -> "Implicit around via `A` or `S-a` are disabled in your config"
    NestedTrans           -> "Encountered 'Transparent' outside of top-level layer"
    InvalidComposeKey     -> "Encountered invalid button as Compose key"
    LengthMismatch t l s  -> mconcat
      [ "Mismatch between length of 'defsrc' and deflayer <", T.unpack t, ">\n"
      , "Source length: ", show s, "\n"
      , "Layer length: ", show l ]
    NotAKeycode       b   -> "Encountered non keycode button in 'defsrc': " <> show b


instance Exception JoinError

data Hand = LeftHand | RightHand deriving Eq

-- | Joining Config
data JCfg = JCfg
  { _cmpKey  :: Button  -- ^ How to prefix compose-sequences
  , _implArnd :: ImplArnd -- ^ How to handle implicit `around`s
  , _kes     :: [KExpr] -- ^ The source expressions we operate on
  , _settings :: DefSettings
  , _composePause :: Either JoinError (Maybe Button)
  , _handMap :: Maybe (M.HashMap Keycode Hand)
  }
makeLenses ''JCfg

defJCfg :: [KExpr] -> Either JoinError JCfg
defJCfg es = case onlyOne (extract _KDefCfg es) of
  Left None -> Left (MissingBlock "defcfg")
  Left Duplicate -> Left (DuplicateBlock "defcfg")
  Right cfg -> do
    assignments <- joinHands (extract _KDefHands es)
    pure JCfg
      { _cmpKey = emitB KeyRightAlt
      , _implArnd = IAAround
      , _kes = es
      , _settings = cfg
      , _handMap = assignments
      -- Preserve lazy validation: duplicate delays only matter at the first
      -- compose sequence, which may itself appear inside the compose key.
      , _composePause = fmap delayButton <$> delaySetting cfg "cmp-seq-delay" _SCmpSeqDelay Nothing
      }

-- Hand assignments describe physical positions, including fallthrough keys
-- omitted from a sparse defsrc. Compile once and share across all layers.
joinHands :: [([Keycode],[Keycode])] -> Either JoinError (Maybe (M.HashMap Keycode Hand))
joinHands [] = Right Nothing
joinHands [(ls,rs)]
  | null ls || null rs = Left (InvalidHands "both hands need at least one key")
  | otherwise = Just <$> foldM assign M.empty (map (,LeftHand) ls <> map (,RightHand) rs)
  where
    assign table (k,hand)
      | M.member k table = Left (InvalidHands ("duplicate key " <> tshow k))
      | otherwise = Right (M.insert k hand table)
joinHands _ = Left (DuplicateBlock "defhands")

sameHand :: M.HashMap Keycode Hand -> Keycode -> Keycode -> Bool
sameHand hands a b = case M.lookup a hands of
  Nothing -> False
  Just hand -> M.lookup b hands == Just hand

-- | Monad in which we join, just Except over Reader
newtype J a = J { unJ :: ExceptT JoinError (Reader JCfg) a }
  deriving ( Functor, Applicative, Monad
           , MonadError JoinError , MonadReader JCfg)

-- | Perform a joining computation
runJ :: J a -> JCfg -> Either JoinError a
runJ j = runReader (runExceptT $ unJ j)

--------------------------------------------------------------------------------
-- $full

-- | Turn a list of KExpr into a CfgToken, throwing errors when encountered.
--
-- NOTE: We start joinConfig with the default JCfg, but joinConfig might locally
-- override settings by things it reads from the config itself.
joinConfigIO :: HasLogFunc e => [KExpr] -> RIO e CfgToken
joinConfigIO es = do
  expanded <- forM es $ \case
    KDefAutocorrect (Just path) stops pairs -> do
      text <- readFileUtf8 (unpack path)
      entries <- either (throwM . InvalidAutocorrect) pure (AC.filePairs text)
      pure (KDefAutocorrect Nothing stops (entries <> pairs))
    expr -> pure expr
  either throwM pure (defJCfg expanded >>= runJ joinConfig)

-- | Extract anything matching a particular prism from a list
extract :: Prism' a b -> [a] -> [b]
extract p = mapMaybe (preview p)

data SingletonError
  = None
  | Duplicate

-- | Take the head of a list, or else throw the appropriate error
onlyOne :: [a] -> Either SingletonError a
onlyOne []  = Left None
onlyOne [x] = Right x
onlyOne _   = Left Duplicate

-- | Update the JCfg and then run the entire joining process
joinConfig :: J CfgToken
joinConfig = getOverride >>= \cfg -> local (const cfg) joinConfig'

-- | Join an entire 'CfgToken' from the current list of 'KExpr'.
joinConfig' :: J CfgToken
joinConfig' = do

  es <- view kes
  cfg <- view settings

  -- Extract the IO settings
  i  <- requiredSetting cfg "input" _SIToken >>= pickInput
  keyboard <- requiredSetting cfg "output" _SOToken >>= pickOutput
  let features = foldl' collectFeatures Set.empty es
      uses feature = Set.member feature features
      o | uses Pointer =
            fmap (\sink -> withPointer <$> sink <*> nativePointer) . keyboard
        | otherwise = keyboard
  ft <- fromMaybe False <$> optionalSetting cfg "fallthrough" _SFallThrough
  al <- fromMaybe False <$> optionalSetting cfg "allow-cmd" _SAllowCmd
  ksd <- delaySetting cfg "key-seq-delay" _SKeySeqDelay (Just 1)

  -- Extract the other blocks and join them into a keymap
  let als = extract _KDefAlias es
  let lys = extract _KDefLayer es
  let srcs = extract _KDefSrc es
  (km, fl, combos') <- joinKeymap srcs als lys
  let triples = extract _KDefTri es
  for_ triples $ \(a,b,c) -> for_ [a,b,c] $ \name ->
    unless (S.member name (km^.L.maps)) $ throwError (MissingLayer name)
  rules' <- either (throwError . InvalidTri) pure (Rules.compile triples)
  excluded <- case extract _KDefRepeat es of
    [] -> pure []
    [ks] -> pure ks
    _ -> throwError (DuplicateBlock "defrepeat")
  corrections <- case extract _KDefAutocorrect es of
    [] | uses CorrectionControl -> throwError (InvalidAutocorrect "missing dictionary")
       | otherwise -> pure Nothing
    [(_,stops,pairs)] -> Just <$> either (throwError . InvalidAutocorrect) pure (AC.compile stops pairs)
    _ -> throwError (DuplicateBlock "defautocorrect")
  -- One-shots share the override resolver's modifier/release ownership
  -- even when no replacement rules are configured.
  let shots = uses OneShot
  overrides <- case concat (extract _KDefOverride es) of
    [] | not shots && not (uses MagicSwap) -> pure Nothing
    rules -> do
      let names = S.fromList (map _layerName lys)
      for_ rules $ \(Override.Rule scope _ _ _ _) -> for_ scope $ \name ->
        unless (S.member name names) $ throwError (MissingLayer name)
      Just <$> either (throwError . InvalidOverride) pure (Override.compile rules)

  pure $ CfgToken
    { _snk   = o
    , _src   = i
    , _km    = km
    , _fstL  = fl
    , _flt   = ft
    , _allow = al
    , _ksd   = ksd
    , _combos = combos'
    , _needsHistory = isJust corrections || uses OutputTracking
    , _needsPointer = uses Pointer
    , _corrections = corrections
    , _repeatIgnore = excluded
    , _needsFlow = uses FlowTap
    , _needsQuickTap = uses QuickTap
    , _needsSwap = uses SwapHands
    , _needsKeyLock = uses KeyLock
    , _needsLeader = uses Leader
    , _layerRules = rules'
    , _needsOneShot = shots
    , _overridePlan = overrides
    }

data Feature = Pointer | CorrectionControl | OneShot | MagicSwap | OutputTracking
             | FlowTap | QuickTap | SwapHands | KeyLock | Leader
  deriving (Eq, Ord)

-- Walk each button tree once and retain only the flags. Inspect aliases at
-- their definitions so repeated references and forward references cost alike.
collectFeatures :: Set Feature -> KExpr -> Set Feature
collectFeatures acc expr = case expr of
  KDefAlias pairs -> foldl' pair acc pairs
  KDefLayer (DefLayer _ entries) -> foldlOf' (each . _LButton) button acc entries
  KDefCombo _ _ pairs -> foldl' pair acc pairs
  _ -> acc
  where
    pair fs (_, b) = button fs b
    button fs (KEmit _) = fs
    button fs b = foldlOf' cosmos collect fs b
    collect fs b = case b of
      KMouseMove{} -> Set.insert Pointer fs
      KMouseScroll{} -> Set.insert Pointer fs
      KMouseButton{} -> Set.insert Pointer fs
      KAutocorrectToggle -> Set.insert CorrectionControl fs
      KAutocorrectUndo -> Set.insert CorrectionControl fs
      KOneShotMod{} -> Set.insert OneShot fs
      KOneShotLayer{} -> Set.insert OneShot fs
      KMagicSwap{} -> Set.insert MagicSwap fs
      KFlowTap{} -> Set.insert FlowTap fs
      KQuickTap{} -> Set.insert QuickTap fs
      KSwapHands{} -> Set.insert SwapHands fs
      KKeyLock -> Set.insert KeyLock fs
      KLeader{} -> Set.insert Leader fs
      KRepeat -> Set.insert OutputTracking fs
      KUnicodePair{} -> Set.insert OutputTracking fs
      KAutoShift{} -> Set.insert OutputTracking fs
      KAlternateRepeat{} -> Set.insert OutputTracking fs
      KCapsWord{} -> Set.insert OutputTracking fs
      KMacroRecord{} -> Set.insert OutputTracking fs
      KMacroPlay{} -> Set.insert OutputTracking fs
      KMacroStop -> Set.insert OutputTracking fs
      _ -> fs

--------------------------------------------------------------------------------
-- $settings

-- | Return a JCfg with all settings from defcfg applied to the env's JCfg
getOverride :: J JCfg
getOverride = do
  -- FIXME: duplicates don't throw errors
  env <- ask
  cfg <- view settings
  let getB = joinButton S.empty M.empty
  let go e v = case v of
        SCmpSeq b  -> getB b >>= maybe (throwError InvalidComposeKey)
                                       (\b' -> pure $ set cmpKey b' e)
        SImplArnd ia -> pure $ set implArnd ia e
        _ -> pure e
  foldM go env cfg

-- | Turn a 'HasLogFunc'-only RIO into a function from LogFunc to IO
runLF :: HasLogFunc lf => RIO lf a -> lf -> IO a
runLF = flip runRIO

optionalSetting :: MonadError JoinError m
  => DefSettings -> Text -> Prism' DefSetting a -> m (Maybe a)
optionalSetting cfg name setting =
  case onlyOne (extract setting cfg) of
    Right value    -> pure (Just value)
    Left None      -> pure Nothing
    Left Duplicate -> throwError $ DuplicateSetting name

requiredSetting :: DefSettings -> Text -> Prism' DefSetting a -> J a
requiredSetting cfg name setting = optionalSetting cfg name setting >>=
  maybe (throwError $ MissingSetting name) pure

-- An explicit zero disables the delay even when the default is nonzero.
delaySetting :: MonadError JoinError m
  => DefSettings -> Text -> Prism' DefSetting Int -> Maybe Int -> m (Maybe Int)
delaySetting cfg name setting fallback = optionalSetting cfg name setting >>= \case
  Nothing -> pure fallback
  Just 0  -> pure Nothing
  value   -> pure value

delayButton :: Int -> Button
delayButton ms = onPress (pause (fromIntegral ms))

#ifdef linux_HOST_OS

-- | The Linux correspondence between IToken and actual code
pickInput :: IToken -> J (LogFunc -> IO (Acquire KeySource))
pickInput (KDeviceSource f im) = pure $ runLF (deviceSource64 f im)
pickInput KLowLevelHookSource = throwError $ InvalidOS "LowLevelHookSource"
pickInput (KIOKitSource _)    = throwError $ InvalidOS "IOKitSource"
pickInput (KIOKitRegistryID _) = throwError $ InvalidOS "IOKitRegistryIDSource"
pickInput (KIOKitSerial _ _ _) = throwError $ InvalidOS "IOKitSerialSource"

-- | The Linux correspondence between OToken and actual code
pickOutput :: OToken -> J (LogFunc -> IO (Acquire KeySink))
pickOutput (KUinputSink t init) = pure $ runLF (uinputSink cfg)
  where cfg = defUinputCfg { _keyboardName = T.unpack t
                           , _postInit     = T.unpack <$> init }
pickOutput (KSendEventSink _)   = throwError $ InvalidOS "SendEventSink"
pickOutput KKextSink            = throwError $ InvalidOS "KextSink"

#endif

#ifdef mingw32_HOST_OS

-- | The Windows correspondence between IToken and actual code
pickInput :: IToken -> J (LogFunc -> IO (Acquire KeySource))
pickInput KLowLevelHookSource = pure $ runLF llHook
pickInput (KDeviceSource _ _) = throwError $ InvalidOS "DeviceSource"
pickInput (KIOKitSource _)    = throwError $ InvalidOS "IOKitSource"
pickInput (KIOKitRegistryID _) = throwError $ InvalidOS "IOKitRegistryIDSource"
pickInput (KIOKitSerial _ _ _) = throwError $ InvalidOS "IOKitSerialSource"

-- | The Windows correspondence between OToken and actual code
pickOutput :: OToken -> J (LogFunc -> IO (Acquire KeySink))
pickOutput (KSendEventSink di) = pure $ runLF (sendEventKeySink di)
pickOutput (KUinputSink _ _)   = throwError $ InvalidOS "UinputSink"
pickOutput KKextSink           = throwError $ InvalidOS "KextSink"

#endif

#ifdef darwin_HOST_OS

-- | The Mac correspondence between IToken and actual code
pickInput :: IToken -> J (LogFunc -> IO (Acquire KeySource))
pickInput (KIOKitSource name) = pure $ runLF (iokitSource (T.unpack <$> name))
pickInput (KIOKitRegistryID registryID) = pure $ runLF (iokitRegistryIDSource registryID)
pickInput (KIOKitSerial vendor productID serial) =
  pure $ runLF (iokitSerialSource vendor productID serial)
pickInput (KDeviceSource _ _) = throwError $ InvalidOS "DeviceSource"
pickInput KLowLevelHookSource = throwError $ InvalidOS "LowLevelHookSource"

-- | The Mac correspondence between OToken and actual code
pickOutput :: OToken -> J (LogFunc -> IO (Acquire KeySink))
pickOutput KKextSink            = pure $ runLF kextSink
pickOutput (KUinputSink _ _)    = throwError $ InvalidOS "UinputSink"
pickOutput (KSendEventSink _)   = throwError $ InvalidOS "SendEventSink"

#endif

--------------------------------------------------------------------------------
-- $als

type Aliases = M.HashMap Text DefButton
type LNames  = S.HashSet Text

-- | Build up a hashmap of text to button mappings
--
-- Aliases can refer back to other aliases.
joinAliases :: [DefAlias] -> J Aliases
joinAliases als = do
  let als' = concat als
  case find (not . null . NE.tail) $ NE.groupAllWith fst als' of
    Nothing -> pure ()
    Just ((t, _) :| _) -> throwError $ DuplicateAlias t

  let definitions = M.fromList als'
  foldM resolve definitions (M.keys definitions)
 where
   -- Replace each resolved reference in the working map. Later chains can
   -- stop at that binding without walking its original tail again.
   resolve mp t = case M.lookup t mp of
     Just ref@KRef{} -> do
       terminal <- go mp t ref
       pure $ M.insert t terminal mp
     _ -> pure mp

   go mp t b@(KRef t')
     | t == t' = throwError $ CyclicAlias t
     | otherwise = withDerefAlias mp (go mp t) b
   go _ _ b = pure b

withDerefAlias :: Aliases -> (DefButton -> J a) -> DefButton -> J a
withDerefAlias als f (KRef t) = case M.lookup t als of
  Just b -> f b
  Nothing -> throwError $ MissingAlias t
withDerefAlias _ f b = f b

--------------------------------------------------------------------------------
-- $but

-- | Turn 'Nothing's (caused by joining a KTrans) into the appropriate error.
-- KTrans buttons may only occur in 'DefLayer' definitions.
unnest :: J (Maybe Button) -> J Button
unnest = (maybe (throwError NestedTrans) pure =<<)

fromImplArnd :: DefButton -> DefButton -> ImplArnd -> J DefButton
fromImplArnd _ _ IADisabled        = throwError ImplArndDisabled
fromImplArnd o i IAAround          = pure $ KAround o i
fromImplArnd o i IAAroundOnly      = pure $ KAroundOnly o i
fromImplArnd o i IAAroundWhenAlone = pure $ KAroundWhenAlone o i

-- | Turn a button token into an actual KMonad `Button` value
joinButton :: LNames -> Aliases -> DefButton -> J (Maybe Button)
joinButton ns als =

  -- Define some utility functions
  let ret    = pure . Just
      go     = unnest . joinButton ns als
      jst    = fmap Just
      binary f a b = jst $ f <$> go a <*> go b
      timed f ms t h mtb = jst $ f (fi ms) <$> go t <*> go h <*> traverse go mtb
      inLayer t b
        | S.member t ns = ret b
        | otherwise = throwError $ MissingLayer t
      fi     = fromIntegral
      -- Join the user-supplied buttons once, then reuse the same pause
      -- between them. An explicit zero in a macro still emits a pause.
      sequenceButtons bs gap = maybe id intersperse gap <$> traverse go bs
  in \case
    -- Variable dereference
    b@(KRef _) -> withDerefAlias als (joinButton ns als) b

    -- Various simple buttons
    KEmit c -> ret $ emitB c
    KRepeat -> ret $ repeatButton O.Same
    KMagicSwap a b -> ret $ onPress (magicSwap a b)
    KCapsWord ms -> ret $ capsWord ms
    KMacroRecord n -> ret $ onPress (dynamicMacro (Macro.Record n))
    KMacroPlay n timed -> ret $ onPress (dynamicMacro (Macro.Play n timed))
    KMacroStop -> ret $ onPress (dynamicMacro Macro.Stop)
    KAutocorrectToggle -> ret $ onPress (autocorrect AC.Toggle)
    KAutocorrectUndo -> ret $ onPress (autocorrect AC.Undo)
    KMouseMove dir speed ramp -> ret $ mouse (P.Move dir speed ramp)
    KMouseScroll dir interval -> ret $ mouse (P.Scroll dir interval)
    KMouseButton b -> ret $ mouse (P.Click b)
    KOneShotMod k ms
      | O.modifier k -> ret (oneShot (Shot.Mod k) ms)
      | otherwise -> throwError InvalidOneShotMod
    KOneShotLayer name ms -> inLayer name (oneShot (Shot.Layer name) ms)
    KOneShotCancel -> ret cancelShots
    KAlternateRepeat pairs -> do
      let mappings = concatMap (\(a,b) -> [(a,b),(b,a)]) pairs
          table = Map.fromList mappings
      when (Map.size table /= length mappings || any O.modifier (Map.keys table)) $
        throwError InvalidAlternate
      ret $ repeatButton (O.Alternate table)
    KPressOnly c -> ret $ pressOnly c
    KReleaseOnly c -> ret $ releaseOnly c
    KCommand pr mbR -> ret $ cmdButton pr mbR
    KLayerToggle t -> inLayer t $ layerToggle t
    KLayerLock Nothing -> ret (layerLock Nothing)
    KLayerLock target@(Just t) -> inLayer t (layerLock target)
    KLayerSwitch t -> inLayer t $ layerSwitch t
    KLayerAdd t -> inLayer t $ layerAdd t
    KLayerRem t -> inLayer t $ layerRem t
    KLayerDelay s t -> inLayer t $ layerDelay (fi s) t
    KLayerNext t -> inLayer t $ layerNext t

    -- Various compound buttons
    KUnicodePair plain upper -> binary unicodePair plain upper
    KComposeSeq bs -> do
      gap <- view composePause >>= either throwError pure
      prefix <- view cmpKey
      buttons <- sequenceButtons bs gap
      ret $ tapMacro (prefix : maybe id (:) gap buttons)
    KTapMacro bs mbD -> jst $ tapMacro <$> sequenceButtons bs (delayButton <$> mbD)
    KText bs gap -> jst $ textMacro <$> sequenceButtons bs (delayButton <$> gap)
    KBeforeAfterNext b a -> binary beforeAfterNext b a
    KTapMacroRelease bs mbD ->
      jst $ tapMacroRelease <$> sequenceButtons bs (delayButton <$> mbD)
    KAround o i        -> binary around o i
    KTapNext t h       -> binary tapNext t h
    KTapHold s t h     -> binary (tapHold (fi s)) t h
    KFlowTap ms b      -> jst $ flowTap (fromIntegral ms) <$> go b
    KQuickTap window ms t h mtb -> timed (quickTap (fromIntegral window)) ms t h mtb
    KRetroTap ms t h -> binary (retroTap (fi ms)) t h
    KLeader ms rules -> do
      targets <- traverse (traverse go) rules
      either (throwError . InvalidLeader) ret (leader ms targets)
    KAutoShift ms k
      | ms <= 0 || O.modifier k -> throwError InvalidAutoShift
      | otherwise -> ret (autoShift (fi ms) k)
    KTapHoldNext s t h mtb -> timed tapHoldNext s t h mtb
    KTapNextRelease t h -> binary tapNextRelease t h
    KTapHoldNextRelease ms t h mtb -> timed tapHoldNextRelease ms t h mtb
    KTapNextPress t h  -> binary tapNextPress t h
    KTapHoldNextPress ms t h mtb -> timed tapHoldNextPress ms t h mtb
    KChordalHold ms t h mtb -> do
      hands <- view handMap >>= maybe (throwError (MissingBlock "defhands")) pure
      timed (chordalHold (sameHand hands)) ms t h mtb
    KAroundOnly o i    -> binary aroundOnly o i
    KAroundWhenAlone o i -> binary aroundWhenAlone o i
    KAroundImplicit o i  -> joinButton ns als =<< fromImplArnd o i =<< view implArnd
    KAroundNext b      -> jst $ aroundNext         <$> go b
    KAroundNextSingle b -> jst $ aroundNextSingle <$> go b
    KAroundNextTimeout ms b t -> binary (aroundNextTimeout (fi ms)) b t
    KPause ms          -> jst . pure $ onPress (pause ms)
    KLayerTapToggle name n ms -> inLayer name (layerTapToggle name n (fi ms))
    KSwapHands pairs -> do
      let table = Map.fromList (concatMap (\(a,b) -> [(a,b),(b,a)]) pairs)
      when (Map.size table /= 2 * length pairs) $ throwError InvalidSwap
      ret (swapHands table)
    KKeyLock -> ret keyLock
    KAdjustTerm delta -> ret (adjustTerm delta)
    KTapDance ms t h tt hh -> jst $ tapDance (fi ms) <$> go t <*> go h <*> go tt <*> go hh
    KMultiTap bs d     -> jst $ multiTap <$> go d <*> mapM f bs
      where f (ms, b) = (fi ms,) <$> go b
    KStepped bs        -> jst $ steppedButton <$> mapM go bs
    KStickyKey s d     -> jst $ stickyKey (fi s) <$> go d

    -- Non-action buttons
    KTrans -> pure Nothing
    KBlock -> ret pass


--------------------------------------------------------------------------------
-- $src

type Sources = M.HashMap (Maybe Text) [Maybe Keycode]

-- | Build up a hashmap of text to source mappings.
joinSources :: Aliases -> [DefSrc] -> J Sources
joinSources als = foldM joiner mempty
  where
   joiner :: Sources -> DefSrc -> J Sources
   joiner sources DefSrc{ _srcName = n, _keycodes = ks }
     | n `M.member` sources = throwError $ DuplicateSource n
     | otherwise            = do
        ks' <- for ks $ withDerefAlias als joinKeycode
        let dups = NE.head <$> duplicatesWith id (toList =<< ks')
        unless (null dups) $ throwError $ DuplicateKeyInSource n dups
        pure $ M.insert n ks' sources
    where
     joinKeycode (KEmit k) = pure $ Just k
     joinKeycode KBlock    = pure Nothing
     joinKeycode b         = throwError $ NotAKeycode b

--------------------------------------------------------------------------------
-- $kmap

-- | Join the defsrc, defalias, and deflayer layers into a Keymap of buttons and
-- the name signifying the initial layer to load.
type ComboConfig = (Map (Maybe LayerTag) (Combo.Combos Int), [(Keycode, Button)])

joinCombos :: LNames -> Aliases -> Sources -> J (Maybe ComboConfig)
joinCombos names aliases sources = do
  blocks <- extract _KDefCombo <$> view kes
  case blocks of
    [] -> pure Nothing
    (ms,_,_):_ -> do
      let bad = throwError . InvalidCombo
          keys = S.fromList (catMaybes (concat (M.elems sources)))
      when (ms <= 0 || ms > 60000) $ bad "term must be 1 to 60000 ms"
      rules <- fmap concat $ for blocks $ \(delay,scope,pairs) -> do
        when (delay /= ms) $ bad "all blocks must use the same term"
        for_ scope $ \name -> unless (S.member name names) $ throwError (MissingLayer name)
        for pairs $ \((members,ordered,window,tapMs,holdMs),action) -> do
          when (isJust tapMs && isJust holdMs) $ bad "choose either must-tap or must-hold"
          for_ (catMaybes [window,tapMs,holdMs]) $ \n ->
            when (n <= 0 || n > 60000) $ bad "timing must be 1 to 60000 ms"
          unless (all (`S.member` keys) members) $ bad "member missing from defsrc"
          first <- maybe (throwError (InvalidCombo "empty combo")) pure (listToMaybe members)
          button' <- joinButton names aliases action >>= maybe (throwError NestedTrans) pure
          pure (scope,(members,ordered,fromIntegral (fromMaybe ms window),
                       fromIntegral <$> tapMs,fromIntegral <$> holdMs),(first,button'))
      let scopes = Map.fromList ((Nothing,()) : [(s,()) | (s,_,_) <- rules])
          plan scope _ = either (throwError . InvalidCombo) pure $
            Combo.compileWith (fromIntegral ms)
              [(ks,i) | (i,(s,ks,_)) <- zip [0..] rules, isNothing s || s == scope]
      plans <- Map.traverseWithKey plan scopes
      pure (Just (plans,[b | (_,_,b) <- rules]))

joinKeymap :: [DefSrc] -> [DefAlias] -> [DefLayer] -> J (LMap Button, LayerTag, Maybe ComboConfig)
joinKeymap []   _   _   = throwError $ MissingBlock "defsrc"
joinKeymap _    _   []  = throwError $ MissingBlock "deflayer"
joinKeymap srcs als lys@(firstLayer:_) = do
  let addName acc x
        | S.member x acc = throwError $ DuplicateLayer x
        | otherwise = pure $ S.insert x acc
  nms   <- foldM addName S.empty $ map _layerName lys
  als'  <- joinAliases als                     -- Join aliases into 1 hashmap
  srcs' <- joinSources als' srcs               -- Join all sources into 1 hashmap
  lys'  <- mapM (joinLayer als' nms srcs') lys -- Join all layers
  -- Return the layerstack and the name of the first layer
  combos' <- joinCombos nms als' srcs'
  pure (L.mkLayerStack lys', _layerName firstLayer, combos')

-- | Check and join 1 deflayer.
joinLayer ::
     Aliases                       -- ^ Mapping of names to buttons
  -> LNames                        -- ^ Set of valid layer names
  -> Sources                       -- ^ Mapping of names to source layer
  -> DefLayer                      -- ^ The layer token to join
  -> J (Text, [(Keycode, Button)]) -- ^ The resulting tuple
joinLayer als ns srcs l@(DefLayer n settings) = do
  let bs = [b | LButton b <- settings]
  assocSrc <- optionalLayerSetting l "source" _LSrcName
  implAround <- optionalLayerSetting l "implicit-around" _LImplArnd

  src <- case M.lookup assocSrc srcs of
    Just src -> pure src
    Nothing  -> throwError $ MissingSource assocSrc
  -- Ensure length-match between src and buttons
  when (length bs /= length src) $
    throwError $ LengthMismatch n (length bs) (length src)

  -- Lengths already match. Validate even the buttons at blocked source
  -- positions, but only store bindings for non-transparent mapped keys.
  let collect acc (key:keys) (b:buttons) = do
        joined <- joinButton ns als b
        case (key, joined) of
          (Just kc, Just b') -> collect ((kc, b') : acc) keys buttons
          _ -> collect acc keys buttons
      collect acc _ _ = pure acc
  maybe id (local . set implArnd) implAround $
    (n,) <$> collect [] src bs

optionalLayerSetting :: DefLayer -> Text -> Prism' DefLayerSetting a -> J (Maybe a)
optionalLayerSetting (DefLayer n settings) name setting =
  case onlyOne (extract setting settings) of
    Right x        -> pure $ Just x
    Left None      -> pure Nothing
    Left Duplicate -> throwError $ DuplicateLayerSetting n name

{-|
Module      : KMonad.Args.Parser
Description : How to turn a text-file into config-tokens
Copyright   : (c) David Janssen, 2019
License     : MIT

Maintainer  : janssen.dhj@gmail.com
Stability   : experimental
Portability : non-portable (MPTC with FD, FFI to Linux-only c-code)

We perform configuration parsing in 2 steps:
- 1. We turn the text-file into a token representation
- 2. We check the tokens and turn them into an AppCfg

This module covers step 1.

-}
module KMonad.Args.Parser
  ( -- * Parsing 'KExpr's
    parseTokens
  , loadTokens

  -- * Building Parsers
  , symbol
  , keyword
  , sexpr
  , numP
  , mkTokenP'

  -- * Parsers for Tokens and Buttons
  , otokens
  , itokens
  , buttonP
  , buttonP'
  , implArndButtons
  , implArndP
  , keywordButtons
  , noKeywordButtons
  )
where

import KMonad.Prelude hiding (try, bool)

import KMonad.Parsing
import KMonad.Args.Types
import qualified KMonad.Model.Override as Override
import qualified KMonad.Model.Output as Output
import qualified KMonad.Model.Pointer as P
import KMonad.Keyboard
import KMonad.Keyboard.ComposeSeq



import Data.Char


import qualified KMonad.Util.MultiMap as Q
import qualified RIO.HashMap as M
import qualified RIO.Text as T
import qualified Text.Megaparsec.Char.Lexer as L

--------------------------------------------------------------------------------
-- $run

-- | Try to parse a list of 'KExpr' from 'Text'
parseTokens :: Text -> Either ParseError [KExpr]
parseTokens t = case runParser configP "" t  of
  Left  e -> Left $ ParseError e
  Right x -> Right x

-- | Load a set of tokens from file, throw an error on parse-fail
loadTokens :: FilePath -> RIO e [KExpr]
loadTokens pth = (readFileUtf8 pth <&> parseTokens) >>= \case
  Left e   -> throwM e
  Right xs -> pure xs


--------------------------------------------------------------------------------
-- $basic

-- | Consume whitespace after the provided parser
lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

-- | Consume 1 symbol
symbol :: Text -> Parser ()
symbol = void . L.symbol sc

-- | A predicate to check if a characters /ends/ a word or sequence
isDelimiter :: Char -> Bool
isDelimiter c = c == '(' || c == ')' || c == '"' || isSpace c

terminatorP :: Parser ()
terminatorP = void (satisfy isDelimiter) <|> eof <?> "end of token / delimiter"

-- | Consume all chars until a delimiter is encounterd
word :: Parser Text
word = lexeme . takeWhile1P Nothing $ not . isDelimiter

-- | Run the parser IFF it is terminated
terminated :: Parser a -> Parser a
terminated p = try . lexeme $ p <* lookAhead terminatorP

-- | Keywords are terminated symbols
keyword :: Text -> Parser ()
keyword = terminated . void . string -- `string` intead of `symbol`, since `terminated` already does `lexeme`

keyword' :: Text -> a -> Parser a
keyword' k x = keyword k $> x

-- | Run a parser designed to parse an inner S-expression.
sexpr :: Text -> Parser a -> Parser a
sexpr s p = keyword s *> p

-- | Create a parser that matches symbols to values and only consumes on match.
fromNamed :: [(Text, a)] -> Parser a
fromNamed = choice . map (uncurry keyword')

-- | Run a parser between 2 sets of parentheses
paren :: Parser a -> Parser a
paren = between (symbol "(") (symbol ")")

-- | Run a parser that parser a bool value
boolP :: Parser Bool
boolP = keyword' "true" True <|> keyword' "false" False

-- | Parse an option argument of the form @:keyword value@
optargP :: Text -> Parser p -> Parser p
optargP a p = keyword (":" <> a) *> p
  <?> "Keyword " <> ":" <> unpack a

optarg'P :: Text -> Parser p -> Parser (Maybe p)
optarg'P a = optional . optargP a

-- | Parse based on a liste of sexpressions
mkTokenP :: [(Text, Parser a)] -> Parser a
mkTokenP = mkTokenP' False

mkTokenP' :: Bool -> [(Text, Parser a)] -> Parser a
mkTokenP' toplevel tkns = paren' . choice $ uncurry sexpr <$> tkns
 where
  paren' = if toplevel then id else paren

--------------------------------------------------------------------------------
-- $elem
--
-- Parsers for elements that are not stand-alone KExpr's

keycodeNames :: M.HashMap Text Keycode
keycodeNames = M.fromList [(name, code) | (code, name) <- keyNames ^.. Q.itemed]

-- | Parse a keycode
keycodeP :: Parser Keycode
keycodeP = lookupKey <?> "keycode"
  where
    -- Leave unknown tokens untouched so compose sequences can still match.
    lookupKey = do
      name <- T.takeWhile (not . isDelimiter) <$> getInput
      case M.lookup name keycodeNames of
        Nothing -> empty
        Just code -> keyword' name code

-- | Parse an integer
numP :: Parser Int
numP = terminated L.decimal

-- | Parse text with escaped characters between double quotes.
textP :: Parser Text
textP = lexeme $ char '"' >> T.concat <$> manyTill chunkP (char '"')
  where
    -- Leave escapes, control characters and Unicode to the original lexer.
    chunkP = takeWhile1P Nothing ordinary <|> (T.singleton <$> L.charLiteral)
    ordinary c = c >= ' ' && c <= '~' && c /= '"' && c /= '\\'

-- | Parse a variable reference
derefP :: Parser Text
derefP = char '@' *> word

--------------------------------------------------------------------------------
-- $cmb
--
-- Parsers built up from the basic KExpr's

-- | Consume an entire file of expressions and comments
configP :: Parser [KExpr]
configP = sc *> exprsP <* eof

-- | Parse 0 or more KExpr's
exprsP :: Parser [KExpr]
exprsP = many exprP

-- | Parse 1 KExpr
exprP :: Parser KExpr
exprP = paren . choice $
  [ sexpr "defcfg"    $ KDefCfg   <$> defcfgP
  , sexpr "defsrc"    $ KDefSrc   <$> defsrcP
  , sexpr "deflayer"  $ KDefLayer <$> deflayerP
  , sexpr "defalias"  $ KDefAlias <$> defaliasP
  , sexpr "defrepeat" $ KDefRepeat <$> optargP "ignore" (paren (some keycodeP))
  , sexpr "deftri"    $ KDefTri <$> word <*> word <*> word
  , sexpr "defautocorrect" $ KDefAutocorrect <$> optarg'P "file" textP
      <*> (fromMaybe [KeySpace] <$> optarg'P "boundaries" (paren (some keycodeP)))
      <*> many ((,) <$> textP <*> textP)
  , sexpr "defhands"  $ KDefHands <$> paren (sexpr "left" (some keycodeP))
                                  <*> paren (sexpr "right" (some keycodeP))
  , sexpr "defcombo"  $ KDefCombo <$> numP <*> optarg'P "layer" word
      <*> some (do
        ks <- paren (some keycodeP)
        action <- buttonP
        ordered <- fromMaybe False <$> optarg'P "ordered" boolP
        term <- optarg'P "term" numP
        tap <- optarg'P "must-tap" numP
        hold <- optarg'P "must-hold" numP
        pure ((ks,ordered,term,tap,hold),action))
  , sexpr "defoverride" $ do
      scope <- optarg'P "layer" word
      KDefOverride <$> some (overrideP scope)
  ]

-- Trigger groups accept either side; replacement modifiers must identify
-- concrete keys to send. Leave the final non-modifier for keycodeP.
overrideP :: Maybe Text -> Parser Override.Rule
overrideP scope = do
  (mods,source) <- paren ((,) <$> some triggerMod <*> keycodeP)
  (extra,target) <- paren ((,) <$> some exactMod <*> keycodeP) <|> (([],) <$> keycodeP)
  pure (Override.Rule scope mods source extra target)
  where
    triggerMod = fromNamed [("shift",Override.Shift),("ctrl",Override.Ctrl),
                            ("alt",Override.Alt),("meta",Override.Meta)]
      <|> (Override.Exact <$> exactMod)
    exactMod = try $ do
      k <- keycodeP
      guard (Output.modifier k)
      pure k

--------------------------------------------------------------------------------
-- $but
--
-- All the various ways to refer to buttons

shifted :: Keycode -> DefButton
shifted = KAroundImplicit (KEmit KeyLeftShift) . KEmit

-- | Different ways to refer to shifted versions of keycodes
shiftedNames :: [(Text, DefButton)]
shiftedNames = second shifted <$> cps <> num <> oth <> lng
  where
    cps = zip (map T.singleton ['A'..'Z'])
          [ KeyA, KeyB, KeyC, KeyD, KeyE, KeyF, KeyG, KeyH, KeyI, KeyJ, KeyK, KeyL, KeyM,
            KeyN, KeyO, KeyP, KeyQ, KeyR, KeyS, KeyT, KeyU, KeyV, KeyW, KeyX, KeyY, KeyZ ]
    num = zip (map T.singleton "!@#$%^&*")
          [ Key1, Key2, Key3, Key4, Key5, Key6, Key7, Key8 ]
    oth = zip (map T.singleton "<>:~\"|{}+?")
          [ KeyComma, KeyDot, KeySemicolon, KeyGrave, KeyApostrophe, KeyBackslash
          , KeyLeftBrace, KeyRightBrace, KeyEqual, KeySlash]
    lng = [ ("quot", KeyApostrophe), ("pipe", KeyBackslash), ("cln", KeySemicolon)
          , ("tild", KeyGrave) , ("udrs", KeyMinus)]

-- | Names for various buttons
buttonNames :: [(Text, DefButton)]
buttonNames = shiftedNames <> escp <> util
  where
    -- Escaped versions for reserved characters
    escp = [ ("\\(", shifted Key9), ("\\)", shifted Key0)
           , ("\\_", shifted KeyMinus), ("\\\\", KEmit KeyBackslash)]
    -- Extra names for useful buttons
    util = [ ("_", KTrans), ("XX", KBlock)
           , ("lprn", shifted Key9), ("rprn", shifted Key0)]

modifiers :: [(Text, Keycode)]
modifiers = [ ("S-", KeyLeftShift), ("C-", KeyLeftCtrl)
            , ("A-", KeyLeftAlt),   ("M-", KeyLeftMeta)
            , ("RS-", KeyRightShift), ("RC-", KeyRightCtrl)
            , ("RA-", KeyRightAlt),   ("RM-", KeyRightMeta)]

-- | Parse "X-b" style modded-sequences
moddedP :: Parser DefButton
moddedP = KAroundImplicit <$> prfx <*> buttonP
  where prfx = choice $ map (\(t, p) -> try $ string t $> KEmit p) modifiers

-- | Parse Pxxx as pauses (useful in macros)
pauseP :: Parser DefButton
pauseP = KPause . fromIntegral <$> (char 'P' *> numP)

-- | #()-syntax tap-macro
rmTapMacroP :: Parser DefButton
rmTapMacroP =
  try (symbol "#(")
    >> KTapMacro <$> some buttonP <*> optarg'P "delay" numP
    <* symbol ")"

-- Keep the parse lazy inside the pair: buttonP itself uses this table.
-- Only parse sequences actually used by the configuration, once each.
composeButtons :: M.HashMap Char (Text, Maybe [DefButton])
composeButtons = M.fromList [(c, (s, parse s)) | (s, c, _) <- ssComposed]
 where
  parse = either (const Nothing) Just . runParser (some buttonP <* eof) ""

composeNames :: M.HashMap Text Char
composeNames = M.fromList [(name, c) | (_, c, name) <- ssComposed]

namedComposeP :: Parser DefButton
namedComposeP = do
  plain <- composeNameP
  maybe plain (KUnicodePair plain) <$> optional composeNameP

composeNameP :: Parser DefButton
composeNameP = do
  name <- textP <|> word
  case M.lookup name composeNames >>= (`M.lookup` composeButtons) of
    Nothing -> fail $ "Unknown Unicode compose name: " <> unpack name
    Just entry -> KComposeSeq <$> composeEntry entry

-- Translate once, treating punctuation as data even when it has syntax in a keymap.
textButtonP :: Parser DefButton
textButtonP = do
  literal <- textP
  gap <- optarg'P "delay" $ do
    ms <- terminated L.decimal :: Parser Integer
    when (ms > 60000) $ fail "Text delay must be 0 to 60000 ms"
    pure (fromInteger ms)
  pairs <- fromMaybe [] <$> optarg'P "layout" (paren (some (paren mapping)))
  let layout = M.fromList pairs
  when (M.size layout /= length pairs) $ fail "Duplicate text layout character"
  buttons <- traverse (stroke layout) (unpack literal)
  pure (KText buttons gap)
 where
  mapping = do
    name <- textP
    case unpack name of
      [c] -> (c,) <$> ((string "S-" *> (shifted <$> keycodeP)) <|> (KEmit <$> keycodeP))
      _ -> fail "Expected one layout character"
  stroke layout c
    | Just b <- M.lookup c layout = pure b
    | Just b <- lookup c special = pure b
    | Just b <- M.lookup c shiftedTable = pure b
    | Just k <- M.lookup (T.singleton c) keycodeNames = pure (KEmit k)
    | Just entry <- M.lookup c composeButtons = KComposeSeq <$> composeEntry entry
    | otherwise = fail $ "No text mapping for " <> show c
  special = [(' ',KEmit KeySpace),('\n',KEmit KeyEnter),('\t',KEmit KeyTab),
             ('_',shifted KeyMinus),('(',shifted Key9),(')',shifted Key0)]
  shiftedTable = M.fromList [(c,b) | (name,b) <- shiftedNames, [c] <- [unpack name]]

-- | Compose-key sequence
composeSeqP :: Parser [DefButton]
composeSeqP = do
  entry <- terminated $ do
    c <- anySingle <?> "special character"
    -- All compose characters are non-ASCII. Avoid loading the table when
    -- probing a closing delimiter at the end of an ordinary layer.
    if | not (isAscii c), Just entry <- M.lookup c composeButtons -> pure entry
       | otherwise -> fail "Unrecognized compose-char"
  composeEntry entry

composeEntry :: (Text, Maybe [DefButton]) -> Parser [DefButton]
composeEntry (s, buttons) =
  case buttons of
    Nothing -> fail $ "Internal error: Could not parse compose sequence `" <> unpack s <> "`"
    Just b -> pure b

-- | Parse a dead-key sequence as a `+` followed by some symbol
deadkeySeqP :: Parser [DefButton]
deadkeySeqP = do
  c <- terminated $ char '+' *> satisfy (`elem` ("~'^`\"," :: String))

  case runParser buttonP "" (T.singleton c) of
    Left  _ -> fail $ "Internal error: Could not parse deadkey sequence `" <> [c] <> "`"
    Right b -> pure [b]

-- | Parse any button
buttonP :: Parser DefButton
buttonP = buttonP' False

buttonP' :: Bool -> Parser DefButton
buttonP' True = (mkTokenP' True keywordButtons <|> choice noKeywordButtons) <?> "button"
buttonP' False = simpleFirst id ordinaryButton <?> "button"

ordinaryButton :: Parser DefButton
ordinaryButton = mkTokenP keywordButtons <|> choice noKeywordButtons

-- A bare @ means shift-2; only a following word makes it an alias.
-- Keep ambiguous punctuation (notably # before a macro) in the full grammar.
simpleFirst :: (DefButton -> a) -> Parser a -> Parser a
simpleFirst wrap ordinary = getInput >>= \input -> case T.uncons input of
  Just (c, _)
    | not (isAscii c) -> (wrap . KComposeSeq <$> composeSeqP) <|> ordinary
    | c == '@', Just (next, _) <- T.uncons (T.drop 1 input), not (isDelimiter next) ->
        wrap . KRef <$> derefP
    | isAsciiUpper c
    , let prefix = T.take (if c == 'R' then 3 else 2) input
    , T.isSuffixOf "-" prefix
    , Just code <- lookup prefix modifiers ->
        string prefix *> (wrap . KAroundImplicit (KEmit code) <$> buttonP)
    | isAsciiLower c || isDigit c || c == '_' || isAsciiUpper c
    , let name = T.takeWhile (not . isDelimiter) input
    , Just b <- M.lookup name simpleNames -> (try word $> wrap b) <|> ordinary
  _ -> ordinary
  where
    simpleNames = M.union (M.fromList buttonNames) (KEmit <$> keycodeNames)

-- | Parsers for buttons that have a keyword at the start; the format is
-- @(keyword, how to parse the token)@
keywordButtons :: [(Text, Parser DefButton)]
keywordButtons =
  [ (,) "around-implicit"          $ KAroundImplicit        <$> buttonP  <*> buttonP
  , (,) "repeat-key"               $ pure KRepeat
  , (,) "unicode"                    namedComposeP
  , (,) "magic-swap" $ do
      a <- keycodeP
      b <- keycodeP
      unless (a /= b && Output.modifier a && Output.modifier b) $
        fail "magic-swap requires two different modifiers"
      pure (KMagicSwap a b)
  , (,) "text"                       textButtonP
  , (,) "caps-word" $ do
      ms <- fromMaybe 5000 <$> optarg'P "timeout" wordTimeout
      activation <- fromMaybe Output.ToggleWord <$> optarg'P "mode"
        (fromNamed [("on",Output.StartWord),("off",Output.StopWord),("toggle",Output.ToggleWord)])
      plain <- fromMaybe [] <$> optarg'P "continue" (paren (some keycodeP))
      upper <- fromMaybe [] <$> optarg'P "shift" (paren (some keycodeP))
      when (any Output.modifier (plain <> upper) || any (`elem` plain) upper) $
        fail "Caps Word lists require disjoint non-modifier keys"
      pure (KCapsWord (Output.WordOptions ms activation plain upper))
  , (,) "macro-record"             $ KMacroRecord <$> slot
  , (,) "macro-play"               $ KMacroPlay <$> slot <*> (fromMaybe False <$> optarg'P "timed" boolP)
  , (,) "macro-stop"               $ pure KMacroStop
  , (,) "autocorrect-toggle"        $ pure KAutocorrectToggle
  , (,) "autocorrect-undo"          $ pure KAutocorrectUndo
  , (,) "mouse-move" $ KMouseMove <$> direction <*> pointerArg "speed" 3 1 64
                                              <*> pointerArg "accel" 12 0 1000
  , (,) "mouse-scroll" $ KMouseScroll <$> direction <*> pointerArg "interval" 6 1 1000
  , (,) "mouse-button"             $ KMouseButton <$> choice
      [keyword' "left" P.Primary,keyword' "right" P.Secondary,keyword' "middle" P.Middle]
  , (,) "one-shot-mod"             $ KOneShotMod <$> keycodeP <*> shotTimeout
  , (,) "one-shot-layer"           $ KOneShotLayer <$> word <*> shotTimeout
  , (,) "one-shot-cancel"          $ pure KOneShotCancel
  , (,) "alternate-repeat"         $ KAlternateRepeat <$> many (paren ((,) <$> keycodeP <*> keycodeP))
  , (,) "press-only"               $ KPressOnly             <$> keycodeP
  , (,) "release-only"             $ KReleaseOnly           <$> keycodeP
  , (,) "layer-tap-toggle" $ do
      name <- word
      count <- numP
      ms <- fromMaybe 200 <$> optarg'P "timeout" numP
      when (count < 1 || count > 255 || ms < 1 || ms > 60000) $ fail "invalid tap count or timeout"
      pure (KLayerTapToggle name count ms)
  , (,) "swap-hands" $ KSwapHands <$> some (paren ((,) <$> keycodeP <*> keycodeP))
  , (,) "key-lock" $ pure KKeyLock
  , (,) "tapping-term-inc" $ KAdjustTerm . Just <$> numP
  , (,) "tapping-term-dec" $ KAdjustTerm . Just . negate <$> numP
  , (,) "tapping-term-reset" $ pure (KAdjustTerm Nothing)
  , (,) "tap-dance" $ KTapDance <$> numP <*> optargP "tap" buttonP <*> optargP "hold" buttonP
      <*> optargP "double-tap" buttonP <*> optargP "double-hold" buttonP
  , (,) "multi-tap"                $ KMultiTap              <$> timed    <*> buttonP
  , (,) "stepped"                  $ KStepped               <$> buttonsP
  , (,) "tap-hold"                 $ KTapHold               <$> numP     <*> buttonP <*> buttonP
  , (,) "flow-tap"                 $ KFlowTap               <$> numP     <*> buttonP
  , (,) "quick-tap"                $ KQuickTap <$> numP <*> numP <*> buttonP <*> buttonP <*> timeoutP
  , (,) "retro-tap"                $ KRetroTap <$> numP <*> buttonP <*> buttonP
  , (,) "leader"                   $ KLeader <$> numP <*> some ((,) <$> paren (some keycodeP) <*> buttonP)
  , (,) "auto-shift"               $ KAutoShift             <$> numP     <*> keycodeP
  , (,) "tap-hold-next"            $ KTapHoldNext           <$> numP     <*> buttonP <*> buttonP <*> timeoutP
  , (,) "tap-next-release"         $ KTapNextRelease        <$> buttonP  <*> buttonP
  , (,) "tap-hold-next-release"    $ KTapHoldNextRelease    <$> numP     <*> buttonP <*> buttonP <*> timeoutP
  , (,) "tap-next-press"           $ KTapNextPress          <$> buttonP  <*> buttonP
  , (,) "tap-hold-next-press"      $ KTapHoldNextPress      <$> numP     <*> buttonP <*> buttonP <*> timeoutP
  , (,) "chordal-hold"            $ KChordalHold           <$> numP     <*> buttonP <*> buttonP <*> timeoutP
  , (,) "tap-next"                 $ KTapNext               <$> buttonP  <*> buttonP
  , (,) "layer-toggle"             $ KLayerToggle           <$> word
  , (,) "layer-lock"               $ KLayerLock             <$> optional word
  , (,) "momentary-layer"          $ KLayerToggle           <$> word
  , (,) "layer-switch"             $ KLayerSwitch           <$> word
  , (,) "permanent-layer"          $ KLayerSwitch           <$> word
  , (,) "layer-add"                $ KLayerAdd              <$> word
  , (,) "layer-rem"                $ KLayerRem              <$> word
  , (,) "layer-delay"              $ KLayerDelay            <$> numP     <*> word
  , (,) "layer-next"               $ KLayerNext             <$> word
  , (,) "around-next"              $ KAroundNext            <$> buttonP
  , (,) "around-next-single"       $ KAroundNextSingle      <$> buttonP
  , (,) "before-after-next"        $ KBeforeAfterNext       <$> buttonP  <*> buttonP
  , (,) "around-next-timeout"      $ KAroundNextTimeout     <$> numP     <*> buttonP <*> buttonP
  , (,) "tap-macro"                $ KTapMacro              <$> buttonsP <*> delayP
  , (,) "tap-macro-release"        $ KTapMacroRelease       <$> buttonsP <*> delayP
  , (,) "cmd-button"               $ KCommand               <$> textP    <*> optional textP
  , (,) "pause"                    $ kPause                 <$> numP
  , (,) "sticky-key"               $ KStickyKey             <$> numP     <*> buttonP
  ]
  ++ map (\(nm,_,btn) -> (nm, btn <$> buttonP <*> buttonP)) implArndButtons
 where
  timed :: Parser [(Int, DefButton)]
  slot = keyword' "1" 1 <|> keyword' "2" 2
  direction = choice [keyword' "left" P.Leftward,keyword' "right" P.Rightward,
                      keyword' "up" P.Upward,keyword' "down" P.Downward]
  pointerArg name fallback lo hi = fromMaybe fallback <$> optarg'P name (do
    n <- terminated L.decimal :: Parser Integer
    when (n < lo || n > hi) $ fail $ unpack name <> " must be " <> show lo <> " to " <> show hi
    pure (fromInteger n))
  shotTimeout = fromMaybe 5000 <$> optarg'P "timeout" (do
    ms <- terminated L.decimal :: Parser Integer
    when (ms > 60000) $ fail "One-shot timeout must be 0 to 60000 ms"
    pure (fromInteger ms))
  wordTimeout = do
    ms <- terminated L.decimal :: Parser Integer
    when (ms > toInteger (maxBound :: Word64)) $ fail "Caps Word timeout is too large"
    pure (fromInteger ms)
  timed = many ((,) <$> numP <*> buttonP)
  kPause = KPause . fromIntegral
  buttonsP = some buttonP
  timeoutP = optarg'P "timeout-button" buttonP
  delayP   = optarg'P "delay" numP

implArndButtons :: [(Text, ImplArnd, DefButton -> DefButton -> DefButton)]
implArndButtons =
  [ ("around"           , IAAround         , KAround)
  , ("around-only"      , IAAroundOnly     , KAroundOnly)
  , ("around-when-alone", IAAroundWhenAlone, KAroundWhenAlone)
  ]

-- | Parsers for buttons that do __not__ have a keyword at the start
noKeywordButtons :: [Parser DefButton]
noKeywordButtons =
  [ KComposeSeq <$> deadkeySeqP
  , rmTapMacroP
  , fromNamed buttonNames
  , KRef  <$> derefP
  , moddedP
  , pauseP
  , KEmit <$> keycodeP
  , KComposeSeq <$> composeSeqP
  ]

--------------------------------------------------------------------------------
-- $defcfg

-- | Parse an input token
itokenP :: Parser IToken
itokenP = mkTokenP itokens

-- | Input tokens to parse; the format is @(keyword, how to parse the token)@
itokens :: [(Text, Parser IToken)]
itokens =
  [ ("device-file"   , KDeviceSource . unpack <$> textP <*> ignoreMissingP)
  , ("low-level-hook", pure KLowLevelHookSource)
  , ("iokit-name"    , KIOKitSource <$> optional textP)
  , ("iokit-registry-id", KIOKitRegistryID <$> boundedID 1)
  , ("iokit-serial", KIOKitSerial <$> boundedID 0 <*> boundedID 0 <*> serialP)
  ]
 where
  ignoreMissingP = option False $ optargP "ignore-missing" boolP
  -- Parse before narrowing: wrapping an ID could seize a different keyboard.
  boundedID :: Integral a => Integer -> Parser a
  boundedID lower = do
    n <- terminated L.decimal
    let value = fromInteger n
    when (n < lower || toInteger value /= n) $
      fail "IOKit identifier out of range"
    pure value
  serialP = do
    s <- textP
    when (T.null s || T.any (== '\0') s) $ fail "Invalid IOKit serial"
    pure s

-- | Parse an output token
otokenP :: Parser OToken
otokenP = mkTokenP otokens

-- | Output tokens to parse; the format is @(keyword, how to parse the token)@
otokens :: [(Text, Parser OToken)]
otokens =
  [ ("uinput-sink"    , KUinputSink <$> textP <*> optional textP)
  , ("send-event-sink", KSendEventSink <$> optional ((,) <$> numP <*> numP))
  , ("kext"           , pure KKextSink)
  ]

-- | Parse an impl arnd token
implArndP :: Parser ImplArnd
implArndP = choice $
  keyword' "disabled" IADisabled
  : map (\(s, v, _) -> keyword' s v) implArndButtons

-- | Parse the DefCfg token
defcfgP :: Parser DefSettings
defcfgP = some settingP

-- | All possible configuration options that can be passed in the defcfg block
settingP :: Parser DefSetting
settingP =
  choice
    [ SIToken      <$> sexpr "input"         itokenP
    , SOToken      <$> sexpr "output"        otokenP
    , SCmpSeq      <$> sexpr "cmp-seq"       buttonP
    , SFallThrough <$> sexpr "fallthrough"   boolP
    , SAllowCmd    <$> sexpr "allow-cmd"     boolP
    , SCmpSeqDelay <$> sexpr "cmp-seq-delay" numP
    , SKeySeqDelay <$> sexpr "key-seq-delay" numP
    , SImplArnd    <$> sexpr "implicit-around" implArndP
    ]

--------------------------------------------------------------------------------
-- $defalias

-- | Parse a collection of names and buttons
defaliasP :: Parser DefAlias
defaliasP = many $ (,) <$> word <*> buttonP

--------------------------------------------------------------------------------
-- $defsrc

defsrcP :: Parser DefSrc
defsrcP =
  DefSrc
    <$> optarg'P "name" word
    <*> many buttonP

--------------------------------------------------------------------------------
-- $deflayer

deflayerP :: Parser DefLayer
deflayerP = DefLayer <$> word <*> many layerSettingP

layerSettingP :: Parser DefLayerSetting
layerSettingP = simpleFirst LButton $
  choice
    [ LSrcName   <$> optargP "source" word
    , LImplArnd  <$> optargP "implicit-around" implArndP
    , LButton    <$> (ordinaryButton <?> "button")
    ]

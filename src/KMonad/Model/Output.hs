-- | Resolved keyboard output. Only normal strokes update history; generated
-- repeats go directly to the writer and never feed the input pipeline.
module KMonad.Model.Output
  ( Output, emptyOutput, Intent(..), Repeat(..), resolve, modifier, needsTime
  , withRepeatIgnore
  , shiftDown
  , recording
  , WordOptions(..), WordActivation(..), defaultWord
  , recordTyping, recentTyping, modifierDown, macro, awaiting, withCorrections, resetCorrections ) where

import KMonad.Keyboard
import qualified KMonad.Model.DynamicMacro as D
import qualified KMonad.Model.Autocorrect as AC
import KMonad.Prelude
import qualified RIO.Map as M
import qualified RIO.Set as S
import qualified RIO.List as L

data Repeat = Same | Alternate (Map Keycode Keycode)

data WordActivation = ToggleWord | StartWord | StopWord deriving (Eq,Show,Data)
data WordOptions = WordOptions Word64 WordActivation [Keycode] [Keycode] deriving (Eq,Show,Data)

defaultWord :: Word64 -> WordOptions
defaultWord ms = WordOptions ms ToggleWord [] []

data Intent
  = Stroke KeyEvent
  | Raw KeyEvent
  | Begin KeyEvent Repeat
  | End KeyEvent
  | CapsWord WordOptions
  | BeginCompose
  | EndCompose Output
  | Correct AC.Command

data WordMode = WordMode !WordOptions !Word64

data Output = Output
  { held :: !(Set Keycode)
  , modifiers :: ![Keycode]
  , history :: !(Maybe (Keycode,[Keycode]))
  -- Multiple repeat bindings can share a modifier. Keep the original
  -- stroke until its release even when another key changes history.
  , claims :: !(Map Keycode Int)
  , active :: !(Map KeyEvent [[Keycode]])
  , wordMode :: !(Maybe WordMode)
  , shifted :: !(Set Keycode)
  , lastTyping :: !(Maybe Word64)
  , deck :: !D.Deck
  , corrections :: !(Maybe AC.State)
  , repeatExcluded :: !(Set Keycode)
  }

emptyOutput :: Output
emptyOutput = Output S.empty [] Nothing M.empty M.empty Nothing S.empty Nothing D.emptyDeck Nothing S.empty

recording :: Output -> Bool
recording = D.recording . deck

withRepeatIgnore :: [Keycode] -> Output -> Output
withRepeatIgnore ks s = s { repeatExcluded = S.fromList ks }

withCorrections :: Maybe AC.State -> Output -> Output
withCorrections plan s = s { corrections = plan }

resetCorrections :: Output -> Output
resetCorrections s = case corrections s of
  Nothing -> s
  Just ac -> let (next,_) = AC.command AC.Reset False ac
             in next `seq` s { corrections = Just next }

modifier :: Keycode -> Bool
modifier k = k `elem` [KeyLeftCtrl,KeyRightCtrl,KeyLeftShift,KeyRightShift,
                       KeyLeftAlt,KeyRightAlt,KeyLeftMeta,KeyRightMeta]

opposite :: Map Keycode Keycode -> [Keycode] -> Keycode -> Maybe Keycode
opposite custom mods k = M.lookup k custom <|> fallback
  where
    fallback
      | k == KeyZ && ctrl = Just KeyY
      | k == KeyY && ctrl = Just KeyZ
      | otherwise = L.lookup k defaults
    ctrl = KeyLeftCtrl `elem` mods || KeyRightCtrl `elem` mods
    pairs = [(KeyLeft,KeyRight),(KeyUp,KeyDown),(KeyHome,KeyEnd),
             (KeyPageUp,KeyPageDown),(KeyBackspace,KeyDelete),
             (KeyBack,KeyForward),(KeyPreviousSong,KeyNextSong)]
    defaults = concatMap (\(a,b) -> [(a,b),(b,a)]) pairs

-- Idle expiry is checked on demand. Neither a timer nor an idle callback
-- should lift Shift in the middle of a held letter.
needsTime :: Intent -> Output -> Bool
needsTime _ state | D.recording (deck state) = True
needsTime (CapsWord _) _ = True
needsTime (Stroke e) state = isPress e && isJust (wordMode state)
needsTime _ _ = False

isShift :: Keycode -> Bool
isShift k = k == KeyLeftShift || k == KeyRightShift

heldShifts :: Output -> [Keycode]
heldShifts state = filter (down state) [KeyLeftShift,KeyRightShift]

shiftDown :: Output -> Bool
shiftDown = not . null . heldShifts

-- Keep capture time separate from Caps Word's wall clock. A deferred tap
-- still belongs to the press that initiated it.
recordTyping :: Word64 -> Intent -> Output -> Output
recordTyping at intent state = case intent of
  Stroke e | isPress e ->
    let k = e^.keycode
        text = (capitalize k && k /= KeyMinus) ||
          k `elem` [KeySpace,KeyComma,KeyDot,KeySemicolon,KeyApostrophe,KeySlash]
    in if isShift k then state else state
         { lastTyping = if text && shortcutsUp state then Just at else Nothing }
  Raw e | isPress e -> reset
  Begin _ _ -> reset
  _ -> state
  where reset = state { lastTyping = Nothing }

shortcutsUp :: Output -> Bool
shortcutsUp state = all isShift (modifiers state) &&
  all (\k -> not (modifier k) || isShift k) (M.keys (claims state))

modifierDown :: Output -> Bool
modifierDown state = not (null (modifiers state)) || any modifier (M.keys (claims state))

recentTyping :: Word64 -> Word64 -> Output -> Bool
recentTyping now window state = case lastTyping state of
  Just at -> now >= at && now - at < window && shortcutsUp state
  Nothing -> False

-- Keycode follows the Linux keyboard rows, not alphabetic order.
capitalize :: Keycode -> Bool
capitalize k = (KeyQ <= k && k <= KeyP) || (KeyA <= k && k <= KeyL)
            || (KeyZ <= k && k <= KeyM) || k == KeyMinus

continues :: Keycode -> Bool
continues k = capitalize k || isShift k || (Key1 <= k && k <= Key0)
  || k `elem` [KeyKp0,KeyKp1,KeyKp2,KeyKp3,KeyKp4,KeyKp5,KeyKp6,KeyKp7,KeyKp8,KeyKp9,
               KeyBackspace,KeyDelete]

-- Synthetic Shift shares ownership with repeat and real modifiers. Drop it
-- before a digit or separator even if an earlier letter is still down.
setShifted :: Set Keycode -> Output -> (Output,[KeyEvent])
setShifted keys state
  | null keys == null (shifted state) = (next,[])
  | null keys = releaseClaims [KeyLeftShift] next
  | otherwise = (next { claims = M.insertWith (+) KeyLeftShift 1 (claims state) },
                 [mkPress KeyLeftShift | not (down state KeyLeftShift)])
  where next = state { shifted = keys }

down :: Output -> Keycode -> Bool
down state k = S.member k (held state) || M.member k (claims state)

releaseClaims :: [Keycode] -> Output -> (Output,[KeyEvent])
releaseClaims keys state =
  let dropClaim n = if n == 1 then Nothing else Just (n-1)
      new = foldl' (flip (M.update dropClaim)) (claims state) keys
      next = state { claims = new }
  in (next,map mkRelease (reverse (filter (not . down next) keys)))

-- Time is monotonic milliseconds. A zero interval disables idle expiry.
resolve :: Word64 -> Intent -> Output -> (Output,[KeyEvent])
resolve now intent state
  | D.recording (deck state) =
      let (next,events) = corrected now intent state
      in (next { deck = foldl' (D.capture now) (deck state) events },events)
  | otherwise = corrected now intent state

corrected :: Word64 -> Intent -> Output -> (Output,[KeyEvent])
corrected now intent state = case corrections state of
  Nothing -> resolved
  Just ac -> case intent of
    Correct cmd -> apply (AC.command cmd (null (held state) && null (claims state)) ac)
    Raw _ -> reset
    Begin{} -> reset
    End{} -> reset
    BeginCompose -> reset
    EndCompose{} -> reset
    Stroke e | isPress e ->
      let k = e^.keycode
          idle = held next == S.singleton k && null (claims next)
          upper = any (down next) [KeyLeftShift,KeyRightShift]
      in if not (shortcutsUp next) || down state k || M.member k (claims next)
         then reset
         else apply (AC.press k upper idle ac)
    _ -> resolved
  where
    resolved@(next,events) = resolveStroke now intent state
    reset = (resetCorrections next,events)
    apply (updated,edit) =
      -- Caps Word may lift Shift before the delimiter. Keep that release
      -- ahead of any edit and leave the real delimiter's release untouched.
      let (before,after) = span isRelease events
      in updated `seq` (next { corrections = Just updated },before <> edit <> after)

-- Playback shares claims with Repeat and Caps Word, without changing
-- physical ownership, replacing history or recursively recording.
macro :: D.Command -> Output -> (Output,[KeyEvent],Maybe (Word64,D.Command))
macro cmd state =
  let (next,events,timer) = D.control cmd (deck state)
      step (s,rev) e
        | isPress e =
            let k = e^.keycode
                s' = s { claims = M.insertWith (+) k 1 (claims s) }
            in (s',if down s k then rev else e:rev)
        | otherwise =
            let (s',out) = releaseClaims [e^.keycode] s
            in (s',out <> rev)
      (result,backwards) = foldl' step (state,[]) events
  in (resetCorrections result { deck = next },reverse backwards,timer)

awaiting :: D.Command -> Output -> Bool
awaiting token = D.awaiting token . deck

resolveStroke :: Word64 -> Intent -> Output -> (Output,[KeyEvent])
resolveStroke now intent state = case intent of
  Correct _ -> (state,[])
  -- Both halves run synchronously on the input loop. Hide Shift ownership
  -- while tapping the sequence, including claims from Repeat or Caps Word.
  -- Keep the updated macro deck so recording includes the entire sequence.
  BeginCompose ->
    (state { held = S.filter (not . isShift) (held state)
           , modifiers = filter (not . isShift) (modifiers state)
           , claims = M.delete KeyLeftShift (M.delete KeyRightShift (claims state))
           , shifted = S.empty, wordMode = Nothing }
    ,map mkRelease (heldShifts state))
  EndCompose before ->
    (before { deck = deck state },map mkPress (heldShifts before))
  CapsWord opts@(WordOptions _ activation _ _) ->
    let activeWord = activation == StartWord || (activation == ToggleWord && isNothing current)
    in if activeWord then (state { wordMode = Just (WordMode opts now) },[])
       else setShifted S.empty state { wordMode = Nothing }
  Stroke e | isPress e, isJust (wordMode state) ->
    let k = e^.keycode
        mode = do
          WordMode opts@(WordOptions _ _ plain upper) _ <- current
          guard ((continues k || elem k plain || elem k upper) && all isShift (modifiers state))
          pure (WordMode opts now)
        shouldShift = case mode of
          Just (WordMode (WordOptions _ _ plain upper) _) -> elem k upper || (capitalize k && notElem k plain)
          Nothing -> False
        keys | isNothing mode = S.empty
             | isShift k = shifted state
             | shouldShift = S.insert k (shifted state)
             | otherwise = S.empty
        (prepared,before) = setShifted keys state { wordMode = mode }
        (next,out) = observe True e prepared
    in (next,before <> out)
  Stroke e -> ordinary True e
  Raw e -> ordinary False e
  Begin owner kind ->
    let keys = fromMaybe [] $ do
          (source,mods) <- history state
          target <- case kind of
            Same -> Just source
            Alternate custom -> opposite custom mods source
          -- A second key-down on an already held key cannot produce a
          -- distinct stroke without releasing someone else's key.
          guard (not (down state target))
          pure (mods <> [target])
        new = foldl' (\m k -> M.insertWith (+) k 1 m) (claims state) keys
        owners = M.insertWith (<>) owner [keys] (active state)
    in (state { claims = new, active = owners }, map mkPress (filter (not . down state) keys))
  End owner -> case M.lookup owner (active state) of
    Just (keys:rest) ->
      let owners = if null rest then M.delete owner (active state) else M.insert owner rest (active state)
      in releaseClaims keys state { active = owners }
    _ -> (state,[])
  where
    current = do
      mode@(WordMode (WordOptions ms _ _ _) start) <- wordMode state
      guard (ms == 0 || now - start < ms)
      pure mode
    ordinary remember e
      | isRelease e && S.member (e^.keycode) (shifted state) =
          let (released,out) = observe remember e state
              (next,after) = setShifted (S.delete (e^.keycode) (shifted state)) released
          in (next,out <> after)
      | otherwise = observe remember e state

observe :: Bool -> KeyEvent -> Output -> (Output,[KeyEvent])
observe remember e state =
      let k = e^.keycode
          mods | not (modifier k) = modifiers state
               | isPress e && not remember && S.member k (held state) = modifiers state
               | isPress e = k : modifiers state
               | otherwise = L.delete k (modifiers state)
          shared = modifier k && if isPress e then S.member k (held state) else k `elem` mods
          keys | shared = held state
               | isPress e = S.insert k (held state)
               | otherwise = S.delete k (held state)
          saved | remember && isPress e && not (modifier k) && keep k =
                    let extras = [KeyLeftShift | S.member k (shifted state)]
                        snapshot = reverse (L.nub (filter keep (extras <> modifiers state)))
                    in snapshot `seq` Just (k,snapshot)
                | otherwise = history state
          keep key = not (S.member key (repeatExcluded state))
      in (state { held = keys, modifiers = mods, history = saved },
          [e | not shared && M.notMember k (claims state)])

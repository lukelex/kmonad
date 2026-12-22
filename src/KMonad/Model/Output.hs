-- | Resolved keyboard output. Only normal strokes update history; generated
-- repeats go directly to the writer and never feed the input pipeline.
module KMonad.Model.Output
  ( Output, emptyOutput, Intent(..), Repeat(..), resolve, modifier ) where

import KMonad.Keyboard
import KMonad.Prelude
import qualified RIO.Map as M
import qualified RIO.Set as S
import qualified RIO.List as L

data Repeat = Same | Alternate (Map Keycode Keycode)

data Intent
  = Stroke KeyEvent
  | Raw KeyEvent
  | Begin KeyEvent Repeat
  | End KeyEvent

data Output = Output
  { held :: !(Set Keycode)
  , modifiers :: ![Keycode]
  , history :: !(Maybe (Keycode,[Keycode]))
  -- Multiple repeat bindings can share a modifier. Keep the original
  -- stroke until its release even when another key changes history.
  , claims :: !(Map Keycode Int)
  , active :: !(Map KeyEvent [[Keycode]])
  }

emptyOutput :: Output
emptyOutput = Output S.empty [] Nothing M.empty M.empty

modifier :: Keycode -> Bool
modifier k = k `elem` [KeyLeftCtrl,KeyRightCtrl,KeyLeftShift,KeyRightShift,
                       KeyLeftAlt,KeyRightAlt,KeyLeftMeta,KeyRightMeta]

opposite :: Map Keycode Keycode -> [Keycode] -> Keycode -> Maybe Keycode
opposite custom mods k = M.lookup k custom <|> L.lookup k defaults
  where
    ctrl = any (`elem` mods) [KeyLeftCtrl,KeyRightCtrl]
    pairs = [(KeyLeft,KeyRight),(KeyUp,KeyDown),(KeyHome,KeyEnd),
             (KeyPageUp,KeyPageDown),(KeyBackspace,KeyDelete),
             (KeyBack,KeyForward),(KeyPreviousSong,KeyNextSong)]
            <> if ctrl then [(KeyZ,KeyY)] else []
    defaults = concatMap (\(a,b) -> [(a,b),(b,a)]) pairs

resolve :: Intent -> Output -> (Output,[KeyEvent])
resolve intent state = case intent of
  Stroke e -> observe True e
  Raw e -> observe False e
  Begin owner kind ->
    let keys = fromMaybe [] $ do
          (source,mods) <- history state
          target <- case kind of
            Same -> Just source
            Alternate custom -> opposite custom mods source
          -- A second key-down on an already held key cannot produce a
          -- distinct stroke without releasing someone else's key.
          guard (not (down target))
          pure (mods <> [target])
        new = foldl' (\m k -> M.insertWith (+) k 1 m) (claims state) keys
        owners = M.insertWith (<>) owner [keys] (active state)
    in (state { claims = new, active = owners }, map mkPress (filter (not . down) keys))
  End owner -> case M.lookup owner (active state) of
    Just (keys:rest) ->
      let owners = if null rest then M.delete owner (active state) else M.insert owner rest (active state)
          dropClaim n = if n == 1 then Nothing else Just (n-1)
          new = foldl' (\m k -> M.update dropClaim k m) (claims state) keys
          free k = M.notMember k new && S.notMember k (held state)
      in (state { claims = new, active = owners }, map mkRelease (filter free (reverse keys)))
    _ -> (state,[])
  where
    down k = S.member k (held state) || M.member k (claims state)
    observe remember e =
      let k = e^.keycode
          mods | not (modifier k) = modifiers state
               | isPress e && not remember && S.member k (held state) = modifiers state
               | isPress e = k : modifiers state
               | otherwise = L.delete k (modifiers state)
          shared = modifier k && if isPress e then S.member k (held state) else k `elem` mods
          keys | shared = held state
               | isPress e = S.insert k (held state)
               | otherwise = S.delete k (held state)
          saved | remember && isPress e && not (modifier k) =
                    let snapshot = reverse (L.nub (modifiers state))
                    in snapshot `seq` Just (k,snapshot)
                | otherwise = history state
      in (state { held = keys, modifiers = mods, history = saved },
          [e | not shared && M.notMember k (claims state)])

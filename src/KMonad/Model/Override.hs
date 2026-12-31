-- | Resolve modifier-dependent key replacements before Caps Word and
-- repeat history. Only ordinary input strokes enter this module.
module KMonad.Model.Override
  ( Mod(..), Rule(..), Overrides, compile, apply, applyWith, applyRaw, scoped
  , toggleSwap, remap ) where

import KMonad.Keyboard
import KMonad.Model.Output (modifier)
import KMonad.Prelude
import qualified RIO.List as L
import qualified RIO.Map as M
import qualified RIO.Set as S

data Mod = Shift | Ctrl | Alt | Meta | Exact Keycode deriving (Eq,Ord,Show)
data Rule = Rule (Maybe LayerTag) [Mod] Keycode [Keycode] Keycode deriving (Eq,Show)

-- Remember which binding produced a stroke, including its resolved source
-- key: a macro or a nested button can emit several different keys.
data Pressed = Pressed !KeyEvent !Keycode !Keycode [Mod] [Keycode]

data Overrides = Overrides
  { rules :: !(Map Keycode [Rule])
  , scoped :: !Bool
  , physical :: ![Keycode]
  , pressed :: ![Pressed]
  , swaps :: !(Map Keycode Keycode)
  }

-- A held modifier must be released under the same mapping. Keep pairs
-- disjoint so each toggle is its own inverse.
toggleSwap :: Keycode -> Keycode -> Overrides -> Overrides
toggleSwap a b state
  | a `elem` physical state || b `elem` physical state = state
  | M.lookup a table == Just b = state { swaps = M.delete a (M.delete b table) }
  | M.member a table || M.member b table = state
  | otherwise = state { swaps = M.insert a b (M.insert b a table) }
  where table = swaps state

remap :: Overrides -> KeyEvent -> KeyEvent
remap state e
  | M.null (swaps state) = e
  | otherwise = over keycode (\k -> M.findWithDefault k k (swaps state)) e

members :: Mod -> [Keycode]
members Shift = [KeyLeftShift,KeyRightShift]
members Ctrl = [KeyLeftCtrl,KeyRightCtrl]
members Alt = [KeyLeftAlt,KeyRightAlt]
members Meta = [KeyLeftMeta,KeyRightMeta]
members (Exact k) = [k]

compile :: [Rule] -> Either Text Overrides
compile rs = do
  for_ rs $ \(Rule _ required fromKey added toKey) -> do
    let keys = concatMap members required
    when (null required || not (all modifier (keys <> added))) $
      Left "expected modifier keys before the trigger and replacement"
    when (modifier fromKey || modifier toKey) $
      Left "trigger and replacement must be non-modifier keys"
    when (duplicates keys || duplicates added) $
      Left "duplicate or overlapping modifiers"
  when (duplicates [(layer,k,L.sort mods) | Rule layer mods k _ _ <- rs]) $
    Left "duplicate trigger"
  -- Stable tie-breaking: scoped before global, then most required modifiers,
  -- then declaration order. Index once, never scan unrelated triggers.
  let priority (Rule layer mods _ _ _) = (isNothing layer,negate (length mods))
      table = M.fromListWith (flip (<>)) [(k,[r]) | r@(Rule _ _ k _ _) <- rs]
  pure (Overrides (M.map (L.sortOn priority) table) (any hasLayer rs) [] [] M.empty)
  where
    duplicates xs = S.size (S.fromList xs) /= length xs
    hasLayer (Rule layer _ _ _ _) = isJust layer

-- The newest held key determines which modifiers are visible. An unrelated
-- key temporarily restores the physical modifiers, even during a rollover.
visible :: Overrides -> [Keycode]
visible state = case pressed state of
  Pressed _ _ _ masked added : _ ->
    L.nub (filter (`notElem` concatMap members masked) (physical state) <> added)
  [] -> L.nub (physical state)

-- Explicit press-only buttons can be tapped repeatedly without a matching
-- release. They set modifier state rather than acquiring another hold.
applyRaw :: LayerTag -> KeyEvent -> KeyEvent -> Overrides -> (Overrides,[KeyEvent])
applyRaw layer owner e state
  | isPress e && e^.keycode `elem` physical state = (state,[])
  | isRelease e && e^.keycode `notElem` physical state = (state,[e | e^.keycode `notElem` visible state])
  | otherwise = apply layer owner e state

apply :: LayerTag -> KeyEvent -> KeyEvent -> Overrides -> (Overrides,[KeyEvent])
apply = applyWith []

-- One-shot modifiers belong only to the resolved stroke. They participate
-- in matching but never enter physical ownership or get restored on key-up.
applyWith :: [Keycode] -> LayerTag -> KeyEvent -> KeyEvent -> Overrides -> (Overrides,[KeyEvent])
applyWith extra layer owner e state
  | modifier k =
      let mods = if isPress e then physical state <> [k] else L.delete k (physical state)
          next = state { physical = mods }
      in (next,changes next)
  | isPress e =
      let matches (Rule scope required _ _ _) =
            maybe True (== layer) scope &&
            all (any (`elem` (physical state <> extra)) . members) required
          binding = case L.find matches (M.findWithDefault [] k (rules state)) of
            Just (Rule _ masked _ added replacement) ->
              Pressed owner k replacement masked (filter (`notElem` concatMap members masked) extra <> added)
            Nothing -> Pressed owner k k [] extra
          next = state { pressed = binding : pressed state }
          target = output binding
      in (next,changes next <> [mkPress target | not (held target state)])
  | otherwise = case L.break mine (pressed state) of
      (_,[]) -> (state,[e | not (held k state)])
      (before,b:after) ->
        let next = state { pressed = before <> after }
            target = output b
        in (next,[mkRelease target | not (held target next)] <> changes next)
  where
    k = e^.keycode
    mine (Pressed source key _ _ _) = source == owner && key == k
    output (Pressed _ _ target _ _) = target
    held key = any ((== key) . output) . pressed
    changes next =
      let old = visible state
          new = visible next
      in [mkRelease m | m <- reverse old, m `notElem` new] <>
         [mkPress m | m <- new, m `notElem` old]

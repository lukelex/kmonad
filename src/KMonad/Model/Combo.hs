-- | Recognition over fresh, balanced physical transitions. Times are
-- monotonic milliseconds. Call 'advance' with Nothing at the next deadline.
module KMonad.Model.Combo
  ( Combos, Accepted(..), compile, noCombos, advance, deadline, pendingSince, selectPlan ) where

import KMonad.Keyboard
import KMonad.Prelude
import qualified RIO.List as L
import qualified RIO.Map as M
import qualified RIO.Set as S

type Members = S.Set Keycode
type Rule a = (Members, a)

data Accepted a = Physical Word64 KeyEvent | Chord Word64 Switch a
  deriving (Eq, Show)

data Pending a = Pending
  { expires :: !Word64
  , presses :: ![(Word64, Keycode)]
  , candidates :: ![Rule a]
  , complete :: !(Maybe (Word64, Rule a))
  }

data Combos a = Combos
  { term :: !Word64
  , byMember :: !(Map Keycode [Rule a])
  , pending :: !(Maybe (Pending a))
  -- Nothing means another member already released the chord.
  , owned :: !(Map Keycode (Maybe (Rule a)))
  }

-- Leader-only configurations share the physical event source, but never
-- start a pending chord or need a combo deadline.
noCombos :: Combos a
noCombos = Combos 0 M.empty Nothing M.empty

compile :: Word64 -> [([Keycode], a)] -> Either Text (Combos a)
compile ms rules
  | ms == 0 = Left "Combo term must be positive"
  | any invalid rules = Left "Combos need at least two distinct keys without duplicates"
  | S.size (S.fromList (map fst normalized)) /= length rules = Left "Duplicate combo"
  | otherwise = Right (Combos ms byKey Nothing M.empty)
  where
    invalid (ks,_) = length ks < 2 || S.size (S.fromList ks) /= length ks
    normalized = [(S.fromList ks,a) | (ks,a) <- rules]
    byKey = M.fromListWith (<>) [(k,[r]) | r@(ks,_) <- normalized, k <- S.toList ks]

deadline :: Combos a -> Maybe Word64
deadline = fmap expires . pending

pendingSince :: Combos a -> Maybe Word64
pendingSince c = subtract (term c) <$> deadline c

-- Keep active claims and any prefix already in progress across layer changes.
selectPlan :: Combos a -> Combos a -> Combos a
selectPlan plan c = c { byMember = byMember plan, term = term plan }

-- Settle the longest completed prefix. Preserve timestamps for downstream
-- tap decisions, including any extra keys of a failed longer match.
settle :: Combos a -> Pending a -> (Combos a, [Accepted a])
settle c p =
    let cleared = c { pending = Nothing }
        keys = reverse (presses p)
        replay = map (\(t,k) -> Physical t (mkPress k))
    in case complete p of
      Nothing -> (cleared, replay keys)
      Just (t,r@(ks,a)) ->
        let claims = S.foldr (\k -> M.insert k (Just r)) (owned c) ks
        in (cleared { owned = claims }, Chord t Press a : replay (drop (S.size ks) keys))

advance :: Word64 -> Maybe KeyEvent -> Combos a -> (Combos a, [Accepted a])
advance now input c
  | Just p <- pending c, now >= expires p = flush p
  | Nothing <- input = (c,[])
  | Just e <- input =
    let k = e^.keycode
        pass = (c,[Physical now e])
        extend p rs =
          let ps = (now,k) : presses p
              (exact,longer) = L.partition ((== length ps) . S.size . fst) rs
              best = maybe (complete p) (Just . (now,)) (listToMaybe exact)
              next = Pending (expires p) ps longer best
          in if null longer then settle c next else (c { pending = Just next },[])
    in case (e^.switch, pending c) of
      (Press, Nothing) -> case M.lookup k (byMember c) of
        Nothing -> pass
        Just rs -> extend (Pending (now + term c) [] [] Nothing) rs
      (Press, Just p) -> case filter (S.member k . fst) (candidates p) of
        [] -> flush p
        rs -> extend p rs
      (Release, Just p) -> flush p
      (Release, Nothing) -> case M.lookup k (owned c) of
        Nothing -> pass
        Just Nothing -> (c { owned = M.delete k (owned c) },[])
        Just (Just (ks,a)) ->
          let rest = S.foldr (\key -> M.insert key Nothing) (owned c) ks
          in (c { owned = M.delete k rest }, [Chord now Release a])
  where
    flush p = let (next,batch) = settle c p
                  (final,more) = advance now input next
              in (final,batch <> more)

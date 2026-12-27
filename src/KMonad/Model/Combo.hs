-- | Recognition over fresh, balanced physical transitions. Times are
-- monotonic milliseconds. Call 'advance' with Nothing at the next deadline.
module KMonad.Model.Combo
  ( Combos, Accepted(..), compile, noCombos, advance, deadline, pendingSince, selectPlan ) where

import Data.Bifunctor (second)
import KMonad.Keyboard
import KMonad.Prelude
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
        keys = presses p
        replay = map (\(t,k) -> Physical t (mkPress k))
    in case complete p of
      Nothing -> (cleared, replay (reverse keys))
      Just (t,r@(ks,a)) ->
        let claims = S.foldr (\k -> M.insert k (Just r)) (owned c) ks
            -- Only newer presses following the completed prefix need replay.
            extra = take (length keys - S.size ks) keys
        in (cleared { owned = claims }, Chord t Press a : replay (reverse extra))

advance :: Word64 -> Maybe KeyEvent -> Combos a -> (Combos a, [Accepted a])
advance now input c
  | Just p <- pending c, now >= expires p = flush p
  | Nothing <- input = (c,[])
  | Just e <- input =
    let k = e^.keycode
        pass = (c,[Physical now e])
        extend p =
          let ps = (now,k) : presses p
              count = length ps
              select r@(members,_) rest
                | not (S.member k members) = rest
                | S.size members == count = (Just r, snd rest)
                | otherwise = second (r :) rest
              (exact,longer) = foldr select (Nothing,[]) (candidates p)
              best = maybe (complete p) (Just . (now,)) exact
              next = Pending (expires p) ps longer best
          in case longer of
            [] | isNothing exact -> flush p
               | otherwise -> settle c next
            _ -> (c { pending = Just next },[])
    in case (e^.switch, pending c) of
      (Press, Nothing) -> case M.lookup k (byMember c) of
        Nothing -> pass
        -- Every compiled rule needs at least two keys, so all candidates
        -- survive the first press and none can already be complete.
        Just rs -> (c { pending = Just (Pending (now + term c) [(now,k)] rs Nothing) },[])
      (Press, Just p) -> extend p
      (Release, Just p) -> flush p
      (Release, Nothing) -> case M.lookup k (owned c) of
        Nothing -> pass
        Just Nothing -> (c { owned = M.delete k (owned c) },[])
        Just (Just (ks,a)) ->
          let rest = S.foldr (\key m -> if key == k then m else M.insert key Nothing m) (owned c) ks
          in (c { owned = M.delete k rest }, [Chord now Release a])
  where
    flush p = let (next,batch) = settle c p
                  (final,more) = advance now input next
              in (final,batch <> more)

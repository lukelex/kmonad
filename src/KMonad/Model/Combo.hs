-- | Recognition over fresh, balanced physical transitions. Times are
-- monotonic milliseconds. Call 'advance' with Nothing at the next deadline.
module KMonad.Model.Combo
  ( Combos, Accepted(..), compile, compileWith, noCombos, advance, deadline, pendingSince, selectPlan ) where

import Data.Bifunctor (second)
import KMonad.Keyboard
import KMonad.Prelude
import qualified RIO.Map as M
import qualified RIO.Set as S

type Members = S.Set Keycode
data Rule a = Rule !Members [Keycode] !Word64 (Maybe Word64) (Maybe Word64) a

data Accepted a = Physical Word64 KeyEvent | Chord Word64 Switch a
  deriving (Eq, Show)

data Pending a = Pending
  { expires :: !Word64
  , started :: !Word64
  , presses :: ![(Word64, Keycode)]
  , candidates :: ![Rule a]
  , complete :: !(Maybe (Word64, Rule a))
  }

data Combos a = Combos
  { byMember :: !(Map Keycode (Word64,[Rule a]))
  , pending :: !(Maybe (Pending a))
  -- Nothing means another member already released the chord.
  , owned :: !(Map Keycode (Maybe (Members,a)))
  }

-- Leader-only configurations share the physical event source, but never
-- start a pending chord or need a combo deadline.
noCombos :: Combos a
noCombos = Combos M.empty Nothing M.empty

compile :: Word64 -> [([Keycode], a)] -> Either Text (Combos a)
compile ms rules = compileWith ms [((ks,False,ms,Nothing,Nothing),a) | (ks,a) <- rules]

compileWith :: Word64 -> [(([Keycode],Bool,Word64,Maybe Word64,Maybe Word64),a)] -> Either Text (Combos a)
compileWith ms rules
  | ms == 0 = Left "Combo term must be positive"
  | any invalid rules = Left "Combos need at least two distinct keys without duplicates"
  | S.size (S.fromList ([ks | Rule ks _ _ _ _ _ <- normalized])) /= length rules = Left "Duplicate combo"
  | otherwise = Right (Combos byKey Nothing M.empty)
  where
    invalid ((ks,_,_,_,_),_) = length ks < 2 || S.size (S.fromList ks) /= length ks
    normalized = [Rule (S.fromList ks) (if ordered then ks else []) window tap hold a
                 | ((ks,ordered,window,tap,hold),a) <- rules]
    byKey = M.map index $ M.fromListWith (<>) [(k,[r]) | r@(Rule ks order _ _ _ _) <- normalized,
                              k <- if null order then S.toList ks else take 1 order]

    -- Compute shared prefix windows once, outside the input loop.
    index rs = (foldl' (\n (Rule _ _ ms _ _ _) -> max n ms) 0 rs, rs)

deadline :: Combos a -> Maybe Word64
deadline = fmap expires . pending

pendingSince :: Combos a -> Maybe Word64
pendingSince c = started <$> pending c

-- Keep active claims and any prefix already in progress across layer changes.
selectPlan :: Combos a -> Combos a -> Combos a
selectPlan plan c = c { byMember = byMember plan }

-- Settle the longest completed prefix. Preserve timestamps for downstream
-- tap decisions, including any extra keys of a failed longer match.
settle :: Combos a -> Pending a -> (Combos a, [Accepted a])
settle c p =
    let cleared = c { pending = Nothing }
        keys = presses p
        replay = map (\(t,k) -> Physical t (mkPress k))
    in case complete p of
      Nothing -> (cleared, replay (reverse keys))
      Just (t,Rule ks _ _ _ _ a) ->
        let claim = Just (ks,a)
            claims = S.foldr (\k -> M.insert k claim) (owned c) ks
            -- Only newer presses following the completed prefix need replay.
            extra = take (length keys - S.size ks) keys
        in (cleared { owned = claims }, Chord t Press a : replay (reverse extra))

advance :: Word64 -> Maybe KeyEvent -> Combos a -> (Combos a, [Accepted a])
advance now input c
  | Just p <- pending c, now >= expires p = decide False p
  | Nothing <- input = (c,[])
  | Just e <- input =
    let k = e^.keycode
        pass = (c,[Physical now e])
        extend p =
          let ps = (now,k) : presses p
              count = length ps
              select r@(Rule members order window _ _ _) rest
                | now - started p >= window = rest
                | not matches = rest
                | S.size members == count = (Just r, snd rest)
                | otherwise = second (r :) rest
                where
                  matches
                    | null order = S.member k members
                    | nextKey:_ <- drop (count-1) order = nextKey == k
                    | otherwise = False
              (exact,longer) = foldr select (Nothing,[]) (candidates p)
              best = maybe (complete p) (Just . (now,)) exact
              next = Pending untilTime (started p) ps longer best
              untilTime = case best of
                Just (t,Rule _ _ _ (Just ms) _ _) -> t + ms
                Just (t,Rule _ _ _ _ (Just ms) _) -> t + ms
                _ -> expires p
          in case longer of
            [] | isNothing exact -> decide False p
               | Just (Rule _ _ _ Nothing Nothing _) <- exact -> settle c next
               | otherwise -> (c { pending = Just next },[])
            _ -> (c { pending = Just next },[])
    in case (e^.switch, pending c) of
      (Press, Nothing) -> case M.lookup k (byMember c) of
        Nothing -> pass
        -- Every compiled rule needs at least two keys, so all candidates
        -- survive the first press and none can already be complete.
        Just (window,rs) -> (c { pending = Just (Pending (now + window) now [(now,k)] rs Nothing) },[])
      -- A two-key rule with no competition needs no candidate list rebuild.
      (Press, Just p) | [Rule members order window Nothing Nothing a] <- candidates p
                      , S.size members == 2, S.member k members
                      , null order || drop 1 order == [k]
                      , now - started p < window ->
        let claim = Just (members,a)
            claims = S.foldr (\key -> M.insert key claim) (owned c) members
        in (c { pending = Nothing, owned = claims },[Chord now Press a])
      (Press, Just p) -> extend p
      -- A tap confirmed by release needs only the remaining release markers.
      -- Extra buffered presses still require the normal replay path.
      (Release, Just p)
        | Just (t,Rule ks _ _ (Just ms) Nothing a) <- complete p
        , now < t + ms, length (presses p) == S.size ks, S.member k ks ->
          let rest = S.foldr (\key m -> if key == k then m else M.insert key Nothing m) (owned c) ks
          in (c { pending = Nothing, owned = rest }, [Chord t Press a, Chord now Release a])
      (Release, Just p) -> decide (any ((== k) . snd) (presses p)) p
      (Release, Nothing) -> case M.lookup k (owned c) of
        Nothing -> pass
        Just Nothing -> (c { owned = M.delete k (owned c) },[])
        Just (Just (ks,a)) ->
          let rest = S.foldr (\key m -> if key == k then m else M.insert key Nothing m) (owned c) ks
          in (c { owned = M.delete k rest }, [Chord now Release a])
  where
    decide memberUp p = case complete p of
      Just (t,Rule _ _ _ tap hold _)
        | Just ms <- tap, not memberUp || now >= t + ms -> flush p { complete = Nothing }
        | Just ms <- hold, now < t + ms -> flush p { complete = Nothing }
      _ -> flush p
    flush p = let (next,batch) = settle c p
                  (final,more) = advance now input next
              in (final,batch <> more)

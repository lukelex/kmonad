-- | Prefix recognition on fresh physical events, before combo recognition.
module KMonad.Model.Leader
  ( Plan, compile, State, empty, start, deadline, Decision(..), advance ) where

import KMonad.Keyboard
import KMonad.Prelude
import qualified RIO.Map as M
import qualified RIO.Set as S

data Trie a = Trie (Maybe a) !(Map Keycode (Trie a))
data Plan a = Plan !Word64 !(Trie a)

compile :: Int -> [([Keycode],a)] -> Either Text (Plan a)
compile ms rules
  | ms < 1 || ms > 60000 = Left "timeout must be 1 to 60000 ms"
  | null rules || any (null . fst) rules = Left "expected nonempty sequences"
  | otherwise = Plan (fromIntegral ms) <$> foldM insert blank rules
  where
    blank = Trie Nothing M.empty
    insert (Trie value children) ([],a)
      | isJust value = Left "duplicate sequence"
      | otherwise = Right (Trie (Just a) children)
    insert (Trie value children) (k:ks,a) = do
      child <- insert (M.findWithDefault blank k children) (ks,a)
      pure (Trie value (M.insert k child children))

-- Bind the execution environment once on activation without traversing
-- the trie. The captured events include releases for faithful replay.
data Session a = forall b. Session !Word64 !Word64 !(Trie b) (b -> a)
                                  ![KeyEvent] !(Set Keycode)
data State a = State !(Maybe (Session a)) !(Set Keycode)

empty :: State a
empty = State Nothing S.empty

start :: Word64 -> Plan b -> (b -> a) -> State a -> State a
start now (Plan ms root) bind (State Nothing owned) =
  State (Just (Session ms (now+ms) root bind [] S.empty)) owned
start _ _ _ active = active

deadline :: State a -> Maybe Word64
deadline (State (Just (Session _ end _ _ _ _)) _) = Just end
deadline _ = Nothing

data Decision a = Pass | Consume | Fire a | Replay [KeyEvent] deriving (Eq,Show)

-- The caller settles a due deadline with Nothing before the next input.
-- Only fresh presses extend the window. An exact prefix waits for timeout
-- or a longer match; a mismatch replays the entire attempted sequence.
advance :: Word64 -> Maybe KeyEvent -> State a -> (State a,Decision a)
advance now input state@(State session owned)
  | Just e <- input, isRelease e, S.member (e^.keycode) owned =
      (State session (S.delete (e^.keycode) owned),Consume)
  | Nothing <- session = (state,Pass)
  | Just (Session ms end (Trie value children) bind events down) <- session =
      let finish keys a = (State Nothing (S.union keys owned),Fire (bind a))
          replay xs = (State Nothing owned,Replay (reverse xs))
          keep until' node xs keys = (State (Just (Session ms until' node bind xs keys)) owned,Consume)
      in case input of
        Nothing | now < end -> (state,Consume)
                | otherwise -> maybe (replay events) (finish down) value
        Just e ->
          let k = e^.keycode
              xs = capturedAt now e : events
              keys = S.insert k down
          in case e^.switch of
            Release | S.member k down -> keep end (Trie value children) xs (S.delete k down)
                    | otherwise -> (state,Pass)
            Press -> case M.lookup k children of
              Nothing -> replay xs
              Just (Trie (Just a) more) | M.null more -> finish keys a
              Just node -> keep (now+ms) node xs keys

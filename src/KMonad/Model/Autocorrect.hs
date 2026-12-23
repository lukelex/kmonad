-- | Whole-word matching on resolved US QWERTY strokes. Keep the current
-- word newest first so extending it is constant time. An overlong word
-- stays ineligible until a boundary, even if its suffix matches.
module KMonad.Model.Autocorrect
  ( State, Command(..), compile, filePairs, command, press ) where

import KMonad.Keyboard
import KMonad.Prelude
import Prelude (repeat)
import qualified RIO.Map as M
import qualified RIO.Set as S
import qualified RIO.Text as T
import qualified RIO.Vector.Boxed as V

data Command = Toggle | Undo | Reset
data Trie = Trie !(Maybe [Keycode]) !(Map Keycode Trie)
type Letter = (Keycode,Bool)
data State = State
  { dictionary :: !Trie
  , boundaries :: !(Set Keycode)
  , limit :: !Int
  , enabled :: !Bool
  , buffer :: !(Maybe (Int,[Letter]))
  , undo :: ![KeyEvent]
  }

letters :: V.Vector Keycode
letters = V.fromList . M.elems . M.fromList $ zip "qwertyuiopasdfghjklzxcvbnm"
  ([KeyQ .. KeyP] <> [KeyA .. KeyL] <> [KeyZ .. KeyM])

filePairs :: Text -> Either Text [(Text,Text)]
filePairs text = catMaybes <$> traverse parseLine (zip [1::Int ..] (T.lines text))
  where
    parseLine (n,line) = case T.words (T.takeWhile (/= '#') line) of
      [] -> Right Nothing
      [a,b] -> Right (Just (a,b))
      _ -> Left ("expected two words on dictionary line " <> tshow n)

compile :: [Keycode] -> [(Text,Text)] -> Either Text State
compile stops pairs = do
  when (null stops || any (`notElem` [KeySpace,KeyDot,KeyComma,KeySemicolon]) stops) $
    Left "boundaries must be space, dot, comma or semicolon"
  when (null pairs) $ Left "empty dictionary"
  when (length pairs > 10000) $ Left "too many entries (maximum 10000)"
  trie <- foldM add emptyTrie pairs
  let longest = foldl' max 0 (map (T.length . fst) pairs)
  pure $ State trie (S.fromList stops) longest True (Just (0,[])) []
  where
    emptyTrie = Trie Nothing M.empty
    encode text
      | T.null text || T.length text > 32 = invalid
      | otherwise = T.foldr step (Right []) text
      where
        invalid = Left "expected 1 to 32 lowercase ASCII letters per word"
        step c rest = case letters V.!? (fromEnum c - fromEnum 'a') of
          Nothing -> invalid
          Just k -> (k:) <$> rest
    add root (a,b) = do
      source <- encode a
      target <- encode b
      when (source == target) $ Left "identical source and replacement"
      let insert [] (Trie Nothing children) = Right (Trie (Just target) children)
          insert [] _ = Left ("duplicate word: " <> a)
          insert (k:ks) (Trie value children) = do
            child <- insert ks (M.findWithDefault emptyTrie k children)
            pure (Trie value (M.insert k child children))
      insert (reverse source) root

match :: Trie -> [Letter] -> Maybe [Keycode]
match (Trie value _) [] = value
match (Trie _ children) ((k,_):xs) = M.lookup k children >>= \child -> match child xs

tap :: Keycode -> [KeyEvent]
tap k = [mkPress k,mkRelease k]

render :: [Letter] -> [KeyEvent]
render = go False
  where
    go shifted [] = [mkRelease KeyLeftShift | shifted]
    go shifted ((k,upper):rest) =
      let events = mkPress k : mkRelease k : go upper rest
      in if shifted == upper then events
         else if upper then mkPress KeyLeftShift : events
         else mkRelease KeyLeftShift : events

edit :: [Letter] -> [Letter] -> [KeyEvent]
edit (a:as) (b:bs) | a == b = edit as bs
edit old new = foldr erase (render new) old
  where erase _ rest = mkPress KeyBackspace : mkRelease KeyBackspace : rest

command :: Command -> Bool -> State -> (State,[KeyEvent])
command cmd idle s = case cmd of
  Toggle -> (clear { enabled = not (enabled s) },[])
  Undo -> (clear,if idle then undo s else [])
  Reset -> (clear,[])
  where clear = s { buffer = Just (0,[]), undo = [] }

-- Called before the boundary is emitted. The caller has already resolved
-- Shift and checked for shortcut modifiers and interfering key holds.
press :: Keycode -> Bool -> Bool -> State -> (State,[KeyEvent])
press k upper idle s
  | not (enabled s) = (s,[])
  | S.member k (boundaries s) =
      case correction of
        Just (old,new) | idle && not upper ->
          let back = tap KeyBackspace <> edit new old <> tap k
          in (clear { undo = back },edit old new)
        _ -> (clear,[])
  | k == KeyLeftShift || k == KeyRightShift = (s,[])
  | k == KeyBackspace = (s { buffer = buffer s >>= remove, undo = [] },[])
  | isLetterKey k =
      let next = do
            (n,xs) <- buffer s
            guard (n < limit s)
            pure (n+1,(k,upper):xs)
      in (s { buffer = next, undo = [] },[])
  | otherwise = (s { buffer = Nothing, undo = [] },[])
  where
    clear = s { buffer = Just (0,[]), undo = [] }
    remove (_,[]) = Nothing
    remove (n,_:xs) = Just (n-1,xs)
    correction = do
      (_,rev) <- buffer s
      replacement <- match (dictionary s) rev
      let old = reverse rev
          casing = map snd old
      flags <- case casing of
        True:rest | all not rest -> Just (True : repeat False)
        _ | and casing -> Just (repeat True)
          | not (or casing) -> Just (repeat False)
          | otherwise -> Nothing
      pure (old,zip replacement flags)

-- The three contiguous US keyboard rows used by 'letters'.
isLetterKey :: Keycode -> Bool
isLetterKey k = (KeyQ <= k && k <= KeyP) || (KeyA <= k && k <= KeyL)
             || (KeyZ <= k && k <= KeyM)

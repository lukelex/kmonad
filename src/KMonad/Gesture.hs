-- |

module KMonad.Gesture
  ( Toggle(..), Gesture(..), GestureError(..)
  , tag, tags, tap, around, fromList
  , Gest, GestureReadError(..), prsGesture
  , reserved, tag_, around_, closeTag, openTag, tap_, subg, gest
  )
where

import KMonad.Prelude hiding (try)
import KMonad.Parsing

import Data.Char

import qualified RIO.Seq  as Q
import qualified RIO.Set  as S
import qualified RIO.Text as T


--------------------------------------------------------------------------------

data Toggle a = On a | Off a deriving (Eq, Show, Functor)

-- | A sequence of toggle-changes guaranteed to be valid
newtype Gesture a = Gesture { _gesture :: Q.Seq (Toggle a) }
  deriving (Eq, Show, Functor)

instance Semigroup (Gesture a) where
  (Gesture a) <> (Gesture b) = Gesture $ a <> b
instance Monoid (Gesture a) where
  mempty = Gesture Q.empty

-- | All the ways a '[Toggle a]' can be an invalid 'Gesture'
data GestureError a
  = OffWithoutOn a -- ^ An Off not preceded by an On
  | OnWithoutOff a -- ^ An On not succeeded by an Off
  deriving (Eq, Show)


--------------------------------------------------------------------------------

-- | A lens into the i
tag :: Lens' (Toggle a) a
tag = lens get set
  where get (On x)    = x
        get (Off x)   = x
        set (On _) x  = On x
        set (Off _) x = Off x

-- | A fold of all the unique elements in a gesture
tags :: Ord a => Fold (Gesture a) a
tags = folding $ \(Gesture as) -> toList . S.fromList $ as^..folded.tag

-- | Create a tapping gesture
tap :: a -> Gesture a
tap a = Gesture . Q.fromList $ [On a, Off a]

-- | Wrap a gesture in a toggle iff the id does not already occur
around :: Ord a => a -> Gesture a -> Either (GestureError a) (Gesture a)
around x (Gesture toggles)
  | any ((== x) . view tag) toggles = Left $ OnWithoutOff x
  | otherwise = Right . Gesture $ (On x <| toggles) |> Off x

-- | Create a gesture from a list of toggles
fromList :: Ord a => [Toggle a] -> Either (GestureError a) (Gesture a)
fromList as = validate as $> Gesture (Q.fromList as)

-- Validate in input order without rebuilding an already parsed sequence.
validate :: (Foldable f, Ord a) => f (Toggle a) -> Either (GestureError a) ()
validate toggles = do
  remaining <- foldM step S.empty toggles
  case S.lookupMin remaining of
    Just x  -> Left (OnWithoutOff x)
    Nothing -> Right ()
  where
    step pressed (On c)
      | S.member c pressed = Left (OnWithoutOff c)
      | otherwise = Right (S.insert c pressed)
    step pressed (Off c)
      | S.member c pressed = Right (S.delete c pressed)
      | otherwise = Left (OffWithoutOn c)

--------------------------------------------------------------------------------

type Gest = Q.Seq (Toggle Text)

data GestureReadError
  = GestureParseError ParseError
  | GestureValidateError (GestureError Text)
  deriving Eq

instance Show GestureReadError where
  show (GestureParseError e) = show e
  show (GestureValidateError e) = show e

instance Exception GestureReadError

-- | Parse a Gesture straight from Text
prsGesture :: Text -> Either GestureReadError (Gesture Text)
prsGesture t = case runParser gest "" t of
  Left e -> Left . GestureParseError . ParseError $ e
  Right gs -> first GestureValidateError (validate gs) $> Gesture gs

-- | Characters that may not occur in tag-names
reserved :: [Char]
reserved = "()-~[]"

-- | Parse a series of valid characters as a tag
tag_ :: Parser Text
tag_ = takeWhile1P (Just "tag-character") f
  where f c = not $ isSpace c || c `elem` reserved

-- | Parse a "S-" sequence as 1 tag around another
around_ :: Parser Gest
around_ = tag_ >>= wrapTag

wrapTag :: Text -> Parser Gest
wrapTag a = do
  _ <- char '-'
  b <- named False <|> subg
  pure $ (On a <| b) |> Off a

-- Only standalone tags may open an explicit toggle. Backtrack just the
-- suffix so an incomplete modifier still leaves the original tap.
named :: Bool -> Parser Gest
named allowOpen = do
  a <- tag_
  input <- getInput
  let tapped = pure (_gesture (tap a))
      wrapped = hidden (try (wrapTag a)) <|> tapped
  case T.uncons input of
    Just ('-', _)
      | allowOpen -> hidden (string "-(" $> Q.singleton (On a)) <|> wrapped
      | otherwise -> wrapped
    _ -> tapped

-- | Parse a ")-X" as an OFF-toggle
closeTag :: Parser Gest
closeTag = do
  _ <- string ")-"
  a <- tag_
  pure . Q.singleton $ Off a

-- | Parse a "X-(" as an ON-toggle
openTag :: Parser Gest
openTag = do
  a <- tag_
  _ <- string "-("
  pure . Q.singleton $ On a

-- | Parse only a tag as a tap of that element
tap_ :: Parser Gest
tap_ = _gesture . tap <$> tag_

-- | Parse a [] delimited series as a nested gesture
subg :: Parser Gest
subg = do
  _ <- char '['
  g <- gest
  _ <- char ']'
  pure g

-- | Parse a full gesture
gest :: Parser Gest
gest = do
  let one = lex (named True <|> subg <|> try closeTag)
  es <- some one
  pure $ mconcat es

{-# LANGUAGE ScopedTypeVariables #-}
{-|
Module      : KMonad.Util.LayerStack
Description : A container of overlapping mappings
Copyright   : (c) David Janssen, 2019
License     : MIT
Maintainer  : janssen.dhj@gmail.com
Stability   : experimental
Portability : portable

A 'LayerStack' is a set of different mappings between keys and values, and
provides functionality for keeping track of a `stack` of these mappings. Lookup
in a 'LayerStack' happens by checking the front-most mapping on the stack, and
if that fails, descending deeper.

A 'LayerStack' has 3 type parameters, in the documentation we will refer to
those as:
  - l: The layer key, which is the identifier for the different layers
  - k: The item key, which is the per-layer identifier for different items
  - a: The item (value), which is the value stored for k in a particular layer

'LayerStack' is used to implement the basic keymap logic in KMonad, where the
configuration for a keyboard is essentially a set of layers. Each layer maps
keycodes to buttons, and the entire layers can be overlayed on top of eachother.

-}
module KMonad.Util.LayerStack
  ( -- * Basic types
    -- $types
    Layer
  , mkLayer
  , LayerStack
  , mkLayerStack
  , items
  , maps
  , stack

    -- * Basic operations on LayerStacks
    -- $ops
  , atKey
  , inLayer
  , pushLayer
  , popLayer

    -- * Things that can go wrong with LayerStacks
    -- $err
  , LayerStackError(..)
  , AsLayerStackError(..)
  )

where

import KMonad.Prelude

import qualified RIO.HashMap as M
import qualified RIO.HashSet as S

--------------------------------------------------------------------------------
-- $err

-- | The things that can go wrong with a 'LayerStack'
data LayerStackError l
  = LayerDoesNotExist l   -- ^ Requested use of a non-existing layer
  | LayerNotOnStack   l   -- ^ Requested use of a non-stack layer
  deriving Show
makeClassyPrisms ''LayerStackError

instance (Typeable l, Show l) => Exception (LayerStackError l)

--------------------------------------------------------------------------------
-- $constraints

-- | The type of things that can function as either layer or item keys in a
-- LayerStack.
type CanKey k = (Eq k, Hashable k)

--------------------------------------------------------------------------------
-- $types

-- | A 'Layer' is one of the maps contained inside a 'LayerStack'
newtype Layer k a = Layer { unLayer :: M.HashMap k a}
  deriving (Show, Eq, Ord, Functor, Foldable, Traversable)

-- | Create a new 'Layer' from a 'Foldable' of key-value pairs
mkLayer :: (Foldable t, CanKey k) => t (k, a) -> Layer k a
mkLayer = Layer . M.fromList . toList

-- | A 'LayerStack' is a named collection of maps and a sequence of maps to use
-- for lookup.
data LayerStack l k a = LayerStack
  { _stack :: ![l]                  -- ^ The current stack of layers
  , _maps  :: !(S.HashSet l)        -- ^ A set of all 'Layer' names
  , _items :: !(M.HashMap (l, k) a) -- ^ The map of all the bindings
  } deriving (Show, Eq, Functor)
makeLenses ''LayerStack


-- | Create a new 'LayerStack' from a foldable of foldables.
mkLayerStack :: (Foldable t1, Foldable t2, CanKey k, CanKey l)
  => t1 (l, t2 (k, a)) -- ^ The /alist/ of /alists/ describing the mapping
  -> LayerStack l k a
{-# INLINE mkLayerStack #-}
mkLayerStack nestMaps = LayerStack [] names bindings
  where
    -- Resolve repeated layer names before flattening: a later layer replaces
    -- the entire earlier layer, even when the replacement is empty.
    layers = M.fromList (toList nestMaps)
    names = S.fromList (M.keys layers)
    bindings = M.fromList (M.foldrWithKey addLayer [] layers)
    addLayer n pairs rest = foldr (\(k,v) xs -> ((n,k),v) : xs) rest pairs

--------------------------------------------------------------------------------
-- $ops

-- | Return a fold of all the items currently mapped to the item-key
--
-- This can be used with 'toListOf' to get an overview of all the items
-- currently mapped to an item-key, or more usefully, with 'firstOf' to simply
-- try a lookup like this: `stack^? atKey KeyA`
atKey :: (CanKey l, CanKey k) => k -> Fold (LayerStack l k a) a
atKey c = folding $ \m -> mapMaybe (\n -> M.lookup (n, c) (_items m)) (_stack m)

-- | Try to look up a key in a specific layer, regardless of the stack
inLayer :: (CanKey l, CanKey k) => l -> k -> Fold (LayerStack l k a) a
inLayer l c = folding $ \m -> M.lookup (l, c) (_items m)

-- Rebuild the prefix only on a hit. A new overlay can share the entire stack.
data Removal l = Absent | Removed l [l]

removeFirst :: Eq l => l -> [l] -> Removal l
{-# INLINE removeFirst #-}
removeFirst n = go
  where
    go [] = Absent
    go (x:xs)
      | n == x = Removed x xs
      | otherwise = case go xs of
          Absent -> Absent
          Removed found rest -> Removed found (x:rest)

-- | Add a layer to the front of the stack and return the new 'LayerStack'.
--
-- If the 'Layer' does not exist, return a 'LayerStackError'. If the 'Layer' is
-- already on the stack, bring it to the front.
--
pushLayer :: (CanKey l, CanKey k)
  => l
  -> LayerStack l k a
  -> Either (LayerStackError l) (LayerStack l k a)
{-# INLINE pushLayer #-}
pushLayer n keymap
  | not (S.member n (_maps keymap)) = Left (LayerDoesNotExist n)
  | otherwise = Right $ case removeFirst n (_stack keymap) of
      Absent -> keymap { _stack = n : _stack keymap }
      Removed found rest -> keymap { _stack = found : rest }

-- | Remove a layer from the stack. If the layer index does not exist on the
-- stack, return a 'LayerNotOnStack', if the layer index does not exist at all
-- in the 'LayerStack', return a 'LayerDoesNotExist'.
popLayer :: (CanKey l, CanKey k)
  => l
  -> LayerStack l k a
  -> Either (LayerStackError l) (LayerStack l k a)
{-# INLINE popLayer #-}
popLayer n keymap = case removeFirst n (_stack keymap) of
  Removed _ rest -> Right $ keymap { _stack = rest }
  _ | S.member n (_maps keymap) -> Left $ LayerNotOnStack n
    | otherwise                 -> Left $ LayerDoesNotExist n

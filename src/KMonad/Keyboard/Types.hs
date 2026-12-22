{-# LANGUAGE DeriveAnyClass #-}
module KMonad.Keyboard.Types
  (
    Switch(..)
  , KeyEvent
  , mkKeyEvent
  , comboEvent
  , comboId
  , releaseFor
  , HasKeyEvent(..)
  , KeyPred
  , LayerTag
  , LMap
  )
where

import KMonad.Prelude
import KMonad.Keyboard.Keycode

import qualified KMonad.Util.LayerStack as Ls
import qualified RIO.Vector.Boxed as V

--------------------------------------------------------------------------------
-- $event
--
-- An 'KeyEvent' in KMonad is either the 'Press' or 'Release' of a particular
-- 'Keycode'. A complete list of keycodes can be found in
-- "KMonad.Keyboard.Keycode".

-- | KMonad recognizes 2 different types of actions: presses and releases. Note
-- that we do not handle repeat events at all.
data Switch
  = Press
  | Release
  deriving (Eq, Ord, Show, Enum, Generic, Hashable)

-- | An 'KeyEvent' is a 'Switch' on a particular 'Keycode'
data KeyEvent = KeyEvent
  { _switch  :: Switch  -- ^ Whether the 'KeyEvent' was a 'Press' or 'Release'
  , _keycode :: Keycode -- ^ The 'Keycode' mapped to this 'KeyEvent'
  } | ComboEvent { _switch :: Switch, _keycode :: Keycode, _ruleId :: Int }
  deriving (Eq, Show, Generic, Hashable)
makeClassy ''KeyEvent

-- | Create a new 'KeyEvent' from a 'Switch' and a 'Keycode'
mkKeyEvent :: Switch -> Keycode -> KeyEvent
mkKeyEvent = KeyEvent

-- The first declared member is the source position for myBinding. The
-- separate rule identity keeps physical and virtual release hooks disjoint.
comboEvent :: Switch -> Keycode -> Int -> KeyEvent
comboEvent = ComboEvent

comboId :: KeyEvent -> Maybe Int
comboId (ComboEvent _ _ i) = Just i
comboId _ = Nothing

releaseFor :: KeyEvent -> KeyEvent
releaseFor = set switch Release

-- | A 'Display' instance for 'KeyEvent's that prints them out nicely.
instance Display KeyEvent where
  textDisplay (ComboEvent s _ i) = tshow s <> " combo " <> tshow i
  textDisplay (KeyEvent s c) = fromMaybe (eventLabel s c) (labels V.!? fromEnum c)
    where
      labels = case s of
        Press -> pressLabels
        Release -> releaseLabels

-- As with keycode names, each boxed label is formatted on first use.
pressLabels, releaseLabels :: V.Vector Text
pressLabels = V.fromList (map (eventLabel Press) [minBound .. maxBound])
releaseLabels = V.fromList (map (eventLabel Release) [minBound .. maxBound])

eventLabel :: Switch -> Keycode -> Text
eventLabel Press c = "Press " <> textDisplay c
eventLabel Release c = "Release " <> textDisplay c

-- | An 'Ord' instance, where Press > Release, and otherwise we 'Ord' on the
-- 'Keycode'
instance Ord KeyEvent where
  a `compare` b = case (a^.switch) `compare` (b^.switch) of
    EQ -> compare (a^.keycode,comboId a) (b^.keycode,comboId b)
    x  -> x


-- | Predicate on KeyEvent's
type KeyPred = KeyEvent -> Bool

--------------------------------------------------------------------------------
-- $lmap
--
-- Type aliases for specifying stacked-layer mappings

-- | Layers are identified by a tag that is simply a 'Text' value.
type LayerTag = Text

-- | 'LMap's are mappings from 'LayerTag'd maps from 'Keycode' to things.
type LMap a = Ls.LayerStack LayerTag Keycode a

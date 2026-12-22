{-# LANGUAGE DeriveAnyClass #-}
module KMonad.Keyboard.Types
  (
    Switch(..)
  , KeyEvent
  , mkKeyEvent
  , comboEvent
  , comboId
  , capturedAt
  , captureTime
  , releaseFor
  , HasKeyEvent(..)
  , KeyPred
  , LayerTag
  , LMap
  )
where

import KMonad.Prelude
import Data.Hashable (Hashable(..))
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
  | Captured { _switch :: Switch, _keycode :: Keycode, _origin :: Maybe Int, _stamp :: !Word64 }
  deriving (Show, Generic)
makeClassy ''KeyEvent

-- Capture time travels through Dispatch and Sluice, but is not part of
-- key identity (in particular, release hooks match across timestamps).
capturedAt :: Word64 -> KeyEvent -> KeyEvent
capturedAt t e = Captured (e^.switch) (e^.keycode) (comboId e) t

captureTime :: KeyEvent -> Maybe Word64
captureTime (Captured _ _ _ t) = Just t
captureTime _ = Nothing

instance Eq KeyEvent where
  a == b = a^.switch == b^.switch && a^.keycode == b^.keycode && comboId a == comboId b

instance Hashable KeyEvent where
  hashWithSalt salt e = hashWithSalt salt (e^.switch,e^.keycode,comboId e)

-- | Create a new 'KeyEvent' from a 'Switch' and a 'Keycode'
mkKeyEvent :: Switch -> Keycode -> KeyEvent
mkKeyEvent = KeyEvent

-- The first declared member is the source position for myBinding. The
-- separate rule identity keeps physical and virtual release hooks disjoint.
comboEvent :: Switch -> Keycode -> Int -> KeyEvent
comboEvent = ComboEvent

comboId :: KeyEvent -> Maybe Int
comboId (ComboEvent _ _ i) = Just i
comboId (Captured _ _ i _) = i
comboId _ = Nothing

releaseFor :: KeyEvent -> KeyEvent
releaseFor = set switch Release

-- | A 'Display' instance for 'KeyEvent's that prints them out nicely.
instance Display KeyEvent where
  textDisplay (Captured s c i _) = textDisplay (maybe (KeyEvent s c) (ComboEvent s c) i)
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

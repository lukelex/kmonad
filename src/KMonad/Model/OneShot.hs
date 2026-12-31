-- | One entry per target. Taps arm on release, holds survive multiple
-- strokes, and a second unused tap pins the target until tapped again.
module KMonad.Model.OneShot
  ( Target(..), Event(..), Shots, initial, update, expire, commit, layers, lockedLayers, timed ) where

import KMonad.Keyboard
import KMonad.Prelude hiding (Down)
import qualified RIO.List as L

data Target = Mod Keycode | Layer LayerTag deriving (Eq,Show)
data Event = Down Target | Up Target Word64 | Cancel
data Phase = Held !Int !Bool !Bool -- outstanding presses, used, second tap
           | Armed !(Maybe Word64)
           | Locked
newtype Shots = Shots [(Target,Phase)]

initial :: Shots
initial = Shots []

timed :: Shots -> Bool
timed (Shots xs) = any hasDeadline xs
  where
    hasDeadline (_,Armed (Just _)) = True
    hasDeadline _ = False

expire :: Word64 -> Shots -> Shots
expire now (Shots xs) = Shots (filter alive xs)
  where
    alive (_,Armed (Just end)) = now < end
    alive _ = True

update :: Word64 -> Event -> Shots -> Shots
update now event state = case event of
  Cancel -> initial
  Down target -> case L.lookup target xs of
    Just Locked -> remove target
    Just (Held count used again) -> put target (Held (count+1) used again)
    previous -> put target (Held 1 False (isJust previous))
  Up target ms -> case L.lookup target xs of
    Just (Held count used again)
      | count > 1 -> put target (Held (count-1) used again)
      | used -> remove target
      | again -> put target Locked
      | otherwise -> put target (Armed (if ms == 0 then Nothing else Just (now+ms)))
    _ -> current
  where
    current@(Shots xs) = expire now state
    without t = filter ((/= t) . fst) xs
    remove = Shots . without
    put t p = Shots ((t,p) : without t)

-- Layer order is newest first. Modifier presses follow activation order.
layers :: Shots -> [LayerTag]
layers (Shots xs) = [n | (Layer n,_) <- xs]

lockedLayers :: Shots -> [LayerTag]
lockedLayers (Shots xs) = [n | (Layer n,Locked) <- xs]

commit :: Word64 -> Shots -> (Shots,[Keycode])
commit now state = (Shots (mapMaybe consume xs),reverse [k | (Mod k,_) <- xs])
  where
    Shots xs = expire now state
    consume (_,Armed _) = Nothing
    consume (t,Held count _ _) = Just (t,Held count True False)
    consume entry = Just entry

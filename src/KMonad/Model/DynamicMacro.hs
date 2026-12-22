-- | Bounded recordings of resolved transitions. Only one transport runs
-- at a time; a generation invalidates callbacks left by cancelled playback.
module KMonad.Model.DynamicMacro
  ( Command(..), Deck, emptyDeck, recording, awaiting, capture, control ) where

import KMonad.Keyboard
import KMonad.Prelude
import qualified RIO.List as L
import qualified RIO.Map as M

data Command = Record Int | Stop | Play Int Bool | Tick Word64
  deriving (Eq,Show)

type Clip = [(Word64,KeyEvent)]
data Mode = Idle
          | Writing !Int !Int !Word64 !Clip ![Keycode]
          | Reading !Clip ![Keycode]
data Deck = Deck !(Map Int Clip) !Word64 !Mode

emptyDeck :: Deck
emptyDeck = Deck M.empty 0 Idle

recording :: Deck -> Bool
recording (Deck _ _ Writing{}) = True
recording _ = False

awaiting :: Command -> Deck -> Bool
awaiting token (Deck _ gen Reading{}) = token == Tick gen
awaiting _ _ = False

track :: KeyEvent -> [Keycode] -> [Keycode]
track e ks | isPress e = (e^.keycode) : ks
           | otherwise = L.delete (e^.keycode) ks

-- Reserve space for every outstanding release. Overflow discards the
-- unfinished take and leaves the previous recording intact.
capture :: Word64 -> Deck -> KeyEvent -> Deck
capture now deck@(Deck slots gen (Writing slot count prev rev ks)) e
  | isPress e == ((e^.keycode) `elem` ks) = deck
  | isPress e && count >= 512 = Deck slots gen Idle
  | otherwise =
      let gap = if null rev then 0 else min 60000 (now - prev)
          size = if isPress e then count+1 else count
      in Deck slots gen (Writing slot size now ((gap,e):rev) (track e ks))
capture _ deck _ = deck

-- Delay is relative to the preceding transition. Drain simultaneous
-- events together; at most one timer is outstanding per playback.
control :: Command -> Deck -> (Deck,[KeyEvent],Maybe (Word64,Command))
control cmd deck@(Deck slots gen mode) = case (cmd,mode) of
  (Record slot,_) -> (Deck slots (gen+1) (Writing slot 0 0 [] []),cleanup,Nothing)
  (Stop,Writing slot _ _ rev ks) ->
    let clip = reverse rev <> [(0,mkRelease k) | k <- ks]
    in (Deck (M.insert slot clip slots) gen Idle,[],Nothing)
  (Stop,_) -> (Deck slots gen Idle,cleanup,Nothing)
  (Play _ _,Writing{}) -> unchanged
  (Play slot timed,_) -> case M.lookup slot slots of
    Just clip@(_:_) ->
      let (next,out,timer) = drain (gen+1) timed [] clip
      in (next,cleanup <> out,timer)
    _ -> unchanged
  (Tick token,Reading rest ks) | token == gen -> drain gen True ks rest
  _ -> unchanged
  where
    unchanged = (deck,[],Nothing)
    cleanup = case mode of
      Reading _ ks -> map mkRelease ks
      _ -> []
    drain token timed ks clip =
      let (batch,remaining) = span (\(gap,_) -> not timed || gap == 0) clip
          events = map snd batch
      in case remaining of
        [] -> (Deck slots token Idle,events,Nothing)
        (gap,e):rest ->
          let held = foldl' (flip track) ks events
          in (Deck slots token (Reading ((0,e):rest) held),events,Just (gap,Tick token))

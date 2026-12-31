-- | A shared 16 ms clock drives all held directions. Multiple bindings
-- for the same action share one hold and one acceleration curve.
module KMonad.Model.Pointer
  ( Direction(..), Button(..), Action(..), Event(..), State, initial
  , change, tick, moving, releases ) where

import KMonad.Keyboard.Types
import KMonad.Prelude
import qualified RIO.Map as M

data Direction = Leftward | Rightward | Upward | Downward deriving (Eq,Ord,Show,Data)
data Button = Primary | Secondary | Middle deriving (Eq,Ord,Show,Enum,Data)
data Action = Move Direction Int Int | Scroll Direction Int | Click Button deriving (Eq,Ord,Show)
data Event = Motion Int Int | Wheel Int Int | ButtonEvent Button Switch deriving (Eq,Show)

-- Reference count and elapsed ticks, saturated at full speed.
type State = Map Action (Int,Int)

initial :: State
initial = M.empty

moving :: State -> Bool
moving = any motion . M.keys
  where motion Click{} = False
        motion _ = True

releases :: State -> [Event]
releases s = [ButtonEvent b Release | Click b <- M.keys s]

change :: Switch -> Action -> State -> (State,[Event])
change sw a s = case (sw,M.lookup a s) of
  (Press,Nothing) ->
    let entry = (1,0)
    in (M.insert a entry s,case a of
      Click b -> [ButtonEvent b Press]
      _ -> frame (M.singleton a entry))
  (Press,Just (n,t)) -> (M.insert a (n+1,t) s,[])
  (Release,Nothing) -> (s,[])
  (Release,Just (1,_)) -> (M.delete a s,case a of
    Click b -> [ButtonEvent b Release]
    _ -> [])
  (Release,Just (n,t)) -> (M.insert a (n-1,t) s,[])

tick :: State -> (State,[Event])
tick s = (next,frame next)
  where
    next = M.mapWithKey advance s
    advance action (n,t) = (n,case action of
      Move _ _ ramp -> min (3 * ramp) (t+1)
      Scroll _ interval -> if t+1 >= interval then 0 else t+1
      Click _ -> 0)

frame :: State -> [Event]
frame s = [Motion x y | x /= 0 || y /= 0] <> [Wheel h v | h /= 0 || v /= 0]
  where
    (x,y,h,v) = M.foldlWithKey' add (0,0,0,0) s
    add (a,b,c,d) action (_,t) = case action of
      Move dir speed ramp ->
        let (dx,dy) = vector dir (speed * (1 + t `div` max 1 ramp))
        in (a+dx,b+dy,c,d)
      Scroll dir _ | t == 0 ->
        let (dx,dy) = vector dir 1 in (a,b,c+dx,d-dy)
      _ -> (a,b,c,d)
    vector Leftward n = (-n,0)
    vector Rightward n = (n,0)
    vector Upward n = (0,-n)
    vector Downward n = (0,n)

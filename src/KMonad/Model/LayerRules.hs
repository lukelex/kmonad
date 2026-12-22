-- | Compile derived layers once. Only changes to the layer stack need to
-- evaluate the rules; ordinary lookups use the resulting overlay order.
module KMonad.Model.LayerRules (Rules, none, compile, derive) where

import KMonad.Keyboard
import KMonad.Prelude hiding (none)
import qualified RIO.HashSet as S
import qualified RIO.List as L

type Rule = (LayerTag,LayerTag,LayerTag)
newtype Rules = Rules [Rule]

none :: Rules
none = Rules []

compile :: [Rule] -> Either Text Rules
compile rules
  | any (\(a,b,_) -> a == b) rules = Left "prerequisites must be distinct"
  | S.size (targets rules) /= length rules = Left "duplicate target"
  | otherwise = Rules <$> order rules
  where
    targets xs = S.fromList [c | (_,_,c) <- xs]
    order [] = Right []
    order xs =
      let pending = targets xs
          ready (a,b,_) = not (S.member a pending || S.member b pending)
      in case L.partition ready xs of
        ([],_) -> Left "cyclic dependency"
        (first,rest) -> (first <>) <$> order rest

-- Insert directly above the higher prerequisite, preserving unrelated
-- overlays and the declaration order of rules sharing an insertion point.
-- An explicit copy above that position already has sufficient priority.
derive :: Rules -> LayerTag -> [LayerTag] -> [LayerTag]
derive (Rules rules) base explicit = foldl' add explicit rules
  where
    add stack (a,b,target)
      | active a && active b =
          let (above,below) = break (\n -> n == a || n == b) stack
          in if target `elem` above then stack
             else above <> (target : filter (/= target) below)
      | otherwise = stack
      where active n = n == base || n `elem` stack

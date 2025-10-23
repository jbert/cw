module CW.Game.Grid where

import qualified Data.Bifunctor as Bifunctor
import Data.Map (Map)
import qualified Data.Map as Map

import CW.Game.Grid.Pt (Pt (..))
import qualified CW.UI.Pt as UI

data Grid a = Grid {defaultVal :: a, cellWidth :: Double, entities :: Map Pt a}
    deriving (Show, Eq)

mk :: a -> Double -> Grid a
mk d w = Grid d w Map.empty

within :: UI.Pt -> Bool
within (UI.Pt x y) = and [0 <= x, x <= 1.0, 0 <= y, y <= 1.0]

toList :: Grid a -> [(Pt, a)]
toList (Grid _ _ m) = Map.toList m

fromList :: a -> Double -> [(Pt, a)] -> Grid a
fromList def w l = Grid def w $ Map.fromList l

toListUI :: Grid a -> [(UI.Pt, a)]
toListUI g = map (Bifunctor.first (toUI g)) $ toList g

set :: Grid a -> Pt -> a -> Grid a
set g p b = g{entities = Map.insert p b m}
  where
    m = entities g

get :: Grid a -> Pt -> a
get (Grid def _ m) p = Map.findWithDefault def p m

size :: Grid a -> Int
size (Grid _ w _) = round (1.0 / w)

pts :: Grid a -> [Pt]
pts grid = [Pt ix iy | ix <- [0 .. sz - 1], iy <- [0 .. sz - 1]]
  where
    sz = size grid

uiPts :: Grid a -> [UI.Pt]
uiPts grid = map (toUI grid) (pts grid)

snap :: Grid a -> UI.Pt -> Maybe Pt
snap g upt@(UI.Pt x y)
    | within upt = Just p
    | otherwise = Nothing
  where
    w = cellWidth g
    ix = round (x / w)
    iy = round (y / w)
    p = Pt ix iy

toUI :: Grid a -> Pt -> UI.Pt
toUI g (Pt ix iy) = UI.Pt x y
  where
    w = cellWidth g
    x = w * fromIntegral ix
    y = w * fromIntegral iy

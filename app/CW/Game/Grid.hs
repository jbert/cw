module CW.Game.Grid where

import qualified Data.Bifunctor as Bifunctor
import Data.Map (Map)
import qualified Data.Map as Map

import CW.Game.Grid.Pt (Pt (..))
import qualified CW.UI.Pt as UI

data Grid a = Grid {cellWidth :: Double, buildings :: Map Pt a}
    deriving (Show, Eq)

mk :: Double -> Grid a
mk w = Grid w Map.empty

within :: UI.Pt -> Bool
within (UI.Pt x y) = and [0 <= x, x <= 1.0, 0 <= y, y <= 1.0]

toList :: Grid a -> [(Pt, a)]
toList (Grid _ m) = Map.toList m

toListUI :: Grid a -> [(UI.Pt, a)]
toListUI g = map (Bifunctor.first (toUI g)) $ toList g

set :: Grid a -> Pt -> a -> Grid a
set g p b = g{buildings = Map.insert p b m}
  where
    m = buildings g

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

module CW.Game.Grid where

import qualified Data.Bifunctor as Bifunctor
import Data.Map (Map)
import qualified Data.Map as Map

import CW.Game.Building (Building)
import CW.Game.Grid.Pt (Pt (..))
import qualified CW.UI.Pt as UI

data Grid = Grid {cellWidth :: Double, buildings :: Map Pt Building}
    deriving (Show, Eq)

theCellWidth :: Double
theCellWidth = 0.1

empty :: Grid
empty = Grid theCellWidth Map.empty

within :: UI.Pt -> Bool
within (UI.Pt x y) = and [0 <= x, x <= 1.0, 0 <= y, y <= 1.0]

toList :: Grid -> [(Pt, Building)]
toList (Grid _ m) = Map.toList m

toListUI :: Grid -> [(UI.Pt, Building)]
toListUI g = map (Bifunctor.first (toUI g)) $ toList g

set :: Grid -> Pt -> Building -> Grid
set g p b = g{buildings = Map.insert p b m}
  where
    m = buildings g

snap :: Grid -> UI.Pt -> Maybe Pt
snap g upt@(UI.Pt x y)
    | within upt = Just p
    | otherwise = Nothing
  where
    w = cellWidth g
    ix = round (x / w)
    iy = round (y / w)
    p = Pt ix iy

toUI :: Grid -> Pt -> UI.Pt
toUI g (Pt ix iy) = UI.Pt x y
  where
    w = cellWidth g
    x = w * fromIntegral ix
    y = w * fromIntegral iy

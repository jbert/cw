module CW.Game.HeightMap where

import qualified Data.List as List

import CW.Game.Grid (Grid)
import qualified CW.Game.Grid as Grid
import CW.Game.Grid.Pt (Pt (..))

type HeightMap = Grid Double

mk :: Double -> HeightMap
mk w = List.foldr (\p g -> Grid.set g p 0.5) empty pts
  where
    empty = Grid.mk 0.0 w
    sz = Grid.size empty
    pts = map (`Pt` (sz `div` 2)) [1 .. sz - 1]

module CW.Game.HeightMap where

import qualified Data.List as List
import qualified System.Random as Random

import CW.Game.Grid (Grid)
import qualified CW.Game.Grid as Grid
import CW.Game.Grid.Pt (Pt (..))

type HeightMap = Grid Double

mk :: Double -> HeightMap
mk w = List.foldr (\p g -> Grid.set g p 0.5) hm pts
  where
    hm = empty w
    sz = size hm
    pts = map (`Pt` (sz `div` 2)) [1 .. sz - 1]

empty :: Double -> HeightMap
empty = Grid.mk 0.0

size :: HeightMap -> Int
size = Grid.size

fromList :: Double -> [(Pt, Double)] -> HeightMap
fromList = Grid.fromList 0.0

gen :: (Random.RandomGen g) => g -> Double -> HeightMap
gen g w = fromList w pairs
  where
    hm = empty w
    sz = Grid.size hm
    -- pts = map (`Pt` (sz `div` 2)) [1 .. sz - 1]
    pts = [Pt ix iy | ix <- [0 .. sz - 1], iy <- [0 .. sz - 1]]
    randomHeights = Random.uniformRs (0.0, 1.0) g
    pairs = zip pts randomHeights

module CW.Game.HeightMap where

import qualified Data.List as List
import qualified System.Random as Random

import CW.Game.Grid (Grid)
import qualified CW.Game.Grid as Grid
import CW.Game.Grid.Pt (Pt (..))

-- import qualified CW.UI.Pt as U

-- import qualified CW.Game.HeightMap.Perlin as Perlin

type HeightMap = Grid Double

mk :: Double -> HeightMap
mk w = fromFunc w f
  where
    f _ = 0.5

fromFunc :: Double -> (Pt -> Double) -> HeightMap
fromFunc w f = List.foldr (\p g -> Grid.set g p (f p)) hm (Grid.pts hm)
  where
    hm = empty w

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

{-
perlin :: (Random.SplitGen g) => g -> Double -> HeightMap
perlin g w = fromFunc w (Perlin.sample perl . ptToPerlPt)
  where
    -- perlin grid is coarser by this factor
    perlStep = 10
    perl = Perlin.mk g (w * perlStep)
    ptToPerlPt (Pt ix iy) = U.Pt (fromIntegral ix / perlStep) (fromIntegral iy / perlStep)
    -}

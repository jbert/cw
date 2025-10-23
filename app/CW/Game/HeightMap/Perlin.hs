module CW.Game.HeightMap.Perlin where

import qualified System.Random as Random

import CW.Game.Grid.Pt (Pt (..))
import qualified CW.UI.Pt as U

-- Store the gradient vector at each grid point
type Perlin = [[U.Pt]]

mk :: (Random.RandomGen g) => g -> Int -> Perlin
mk g n = chunksOf (n + 1) vecs
  where
    vecs = take ((n + 1) * (n + 1)) (randNormVecs g)

chunksOf :: Int -> [a] -> [[a]]
chunksOf n l
    | ln == 0 = []
    | ln > n = take n l : chunksOf n (restN n l)
    | otherwise = [l]
  where
    ln = length l
    restN n' = (!! n') . iterate tail

-- unit vectors uniformly distributed over theta in [0, 2*pi)
randNormVecs :: (Random.RandomGen g) => g -> [U.Pt]
randNormVecs g = map (\theta -> U.Pt (cos theta) (sin theta)) thetas
  where
    thetas = Random.uniformRs (0, 2 * pi) g

numCells :: Perlin -> Int
numCells perl = length perl - 1

cellWidth :: Perlin -> Double
cellWidth perl = 1.0 / fromIntegral (numCells perl)

sample :: Perlin -> U.Pt -> Double
-- sample perl uiPt = trace ("SAMPLE: " ++ show v) v
sample perl uiPt = v
  where
    w = cellWidth perl
    corns = corners perl uiPt
    grads = map (get perl) corns
    uiCorns = map (toUI w) corns
    vs = map (`U.sub` uiPt) uiCorns
    dots = zipWith U.dot grads vs
    -- empirically, values range from [-0.4 .. 0.4]
    normalise x = (x + 0.4) / 0.8
    sd = sum dots
    v = normalise sd

get :: Perlin -> Pt -> U.Pt
get perl (Pt x y) = (perl !! y) !! x

corners :: Perlin -> U.Pt -> [Pt]
corners perl p = map (floorPt w) uiCs
  where
    w = cellWidth perl
    weps = w + 1e-6
    uiCs =
        [ p
        , U.add p $ U.Pt 0 weps
        , U.add p $ U.Pt weps 0
        , U.add p $ U.Pt weps weps
        ]

toUI :: Double -> Pt -> U.Pt
toUI w (Pt x y) = U.Pt (iToUI x) (iToUI y)
  where
    iToUI iv = fromIntegral iv * w

floorPt :: Double -> U.Pt -> Pt
floorPt w (U.Pt x y) = Pt (floorCoord w x) (floorCoord w y)

floorCoord :: Double -> Double -> Int
floorCoord step v = floor (v / step)

rands :: (Random.RandomGen g) => g -> [Double]
rands = Random.uniformRs (0.0, 1.0)

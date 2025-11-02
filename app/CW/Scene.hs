module CW.Scene where

import qualified Data.Bifunctor as Bifunctor

import qualified CW.Game as Game
import CW.Game.Building (Building)
import qualified CW.Game.Building as Building
import qualified CW.Game.Grid as Grid
import qualified CW.Game.Grid.Pt as G
import CW.Game.HeightMap (HeightMap)
import qualified CW.Game.Map as Map
import qualified CW.UI as UI
import CW.UI.Button (Button (..))
import qualified CW.UI.Circle as Circle
import CW.UI.Input (Input (..))
import CW.UI.Pt (Pt (..))
import qualified CW.UI.Pt as Pt
import CW.UI.RGB (RGB (..))
import qualified CW.UI.RGB as RGB
import CW.UI.Rect (Rect (..))
import qualified CW.UI.Rect as Rect
import CW.UI.Screen (Config (..))
import qualified CW.UI.Screen as Screen

data Scene d = Scene
    { ticks :: Integer
    , drawables :: [d -> IO ()]
    , buttonConfDrawables :: d -> IO [Button]
    }

mk :: (UI.Drawer d) => Double -> [(Char, Input)] -> Game.State -> Maybe (Scene d)
mk w buttonInputs gs
    | Game.shouldQuit gs = Nothing
    | otherwise = Just $ Scene ts toDraw confDrawers
  where
    ts = Game.ticks gs
    g = Game.buildingGrid gs
    bs = Grid.toListUI g
    buildings = map (drawBuilding w) bs
    m = Game.map gs
    dhm = drawHeightMap (Map.heightMap m)
    ds = drawSources (Map.slimeSources m)
    toDraw = dhm : ds : buildings
    confDrawers = mkUI buttonInputs

drawSources :: (UI.Drawer d) => [Pt] -> d -> IO ()
drawSources pts d = do
    mapM_ (\pt -> UI.drawCircle (Circle.mk pt r) d) pts
  where
    r = 0.02

drawHeightMap :: (UI.Drawer d) => HeightMap -> d -> IO ()
drawHeightMap hm d = do
    mapM_ (\(h, r) -> UI.fillRect (RGB.scale h baseColour) r d) rectPairs
  where
    baseColour = RGB 1.0 0.0 0.0
    sz = Grid.size hm - 1
    w = Grid.cellWidth hm
    gpts = [G.Pt ix iy | ix <- [0 .. sz], iy <- [0 .. sz]]
    -- gpts = [G.Pt ix iy | ix <- [0 .. 30], iy <- [0 .. 30]]
    gridPtPairs gpt@(G.Pt ix iy) = (Grid.get hm gpt, Pt (w * fromIntegral ix) (w * fromIntegral iy))
    ptPairs = map gridPtPairs gpts
    rectPairs = map (Bifunctor.second (\p -> Rect p $ Pt.add p (Pt w w))) ptPairs

drawBuilding :: (UI.Drawer d) => Double -> (Pt, Building) -> d -> IO ()
drawBuilding w' (p, b) = case b of
    Building.Relay -> UI.drawCircle c
      where
        c = Circle.mk p w
    Building.Blaster -> UI.drawRect (Rect.mk bl tr)
      where
        extent = Pt w w
        tr = Pt.add p extent
        bl = Pt.sub p extent
    Building.None -> UI.drawNothing
  where
    w = w' / 2

-- Right hand edge in Game coords (max x)
rh :: Config -> Double
rh conf = fromIntegral w / fromIntegral h
  where
    w = Screen.width conf
    h = Screen.height conf

mkUI :: (UI.Drawer d) => [(Char, Input)] -> d -> IO [Button]
mkUI buttonInputs d = do
    -- dl (Pt uil uit, Pt uil uib)
    let ppairs = zip [0 ..] buttonInputs
    let buttons = map (\(i, (s, inp)) -> Button (butRect i) s inp) ppairs
    mapM_ (\(Button re _ _) -> UI.drawRect re d) buttons
    return buttons
  where
    conf = UI.config d
    uit = 0.0
    uil = 1.0
    -- uib = 1.0
    uir = rh conf
    eps = 0.01
    l = uil + eps
    r = uir - eps
    t = uit + eps
    -- b = uib - eps
    butH = 0.1 - (2 * eps)
    butB :: Int -> Double
    butB n = t + butH * fromIntegral n
    butT :: Int -> Double
    butT n = butB n + butH
    butRect n = Rect (Pt l $ butB n) (Pt r $ butT n)

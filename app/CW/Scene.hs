module CW.Scene where

import qualified CW.Game as Game
import CW.Game.Building (Building)
import qualified CW.Game.Building as Building
import qualified CW.Game.Grid as Grid
import qualified CW.UI as UI
import CW.UI.Button (Button (..))
import qualified CW.UI.Circle as Circle
import CW.UI.Input (Input (..))
import CW.UI.Pt (Pt (..))
import qualified CW.UI.Pt as Pt
import CW.UI.Rect (Rect (..))
import qualified CW.UI.Rect as Rect
import CW.UI.Screen (Config (..))
import qualified CW.UI.Screen as Screen

data Scene = Scene
    { ticks :: Integer
    , drawables :: [UI.Drawer]
    , confDrawables :: [UI.ConfigDrawer]
    }

mk :: Double -> [(Char, Input)] -> Game.State -> Maybe Scene
mk w buttonInputs gs
    | Game.shouldQuit gs = Nothing
    | otherwise = Just $ Scene ts ds [confDrawer]
  where
    ts = Game.ticks gs
    g = Game.buildingGrid gs
    bs = Grid.toListUI g
    ds = map (drawBuilding w) bs
    confDrawer = mkUI buttonInputs

-- cds = mkUI

drawBuilding :: Double -> (Pt, Building) -> UI.Drawer
drawBuilding w' (p, b) = case b of
    Building.Relay -> Circle.drawCircle c
      where
        c = Circle.mk p w
    Building.Blaster -> UI.drawRect (Rect.mk bl tr)
      where
        extent = Pt w w
        tr = Pt.add p extent
        bl = Pt.sub p extent
  where
    w = w' / 2

-- Right hand edge in Game coords (max x)
rh :: Config -> Double
rh conf = fromIntegral w / fromIntegral h
  where
    w = Screen.width conf
    h = Screen.height conf

mkUI :: [(Char, Input)] -> UI.ConfigDrawer
mkUI buttonInputs conf dl = do
    dl (Pt uil uit, Pt uil uib)
    let ppairs = zip [0 ..] buttonInputs
    let buttons = map (\(i, (s, inp)) -> Button (butRect i) s inp) ppairs
    mapM_ (\(Button re _ _) -> UI.drawRect re dl) buttons
    return buttons
  where
    uit = 0.0
    uil = 1.0
    uib = 1.0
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

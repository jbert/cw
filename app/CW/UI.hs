module CW.UI where

import CW.UI.Button (Button)
import CW.UI.Pt (Pt (..))
import CW.UI.RGB (RGB (..))
import CW.UI.Rect (Rect (..))
import CW.UI.Screen (Config)

type DrawLine = (Pt, Pt) -> IO ()

type FillRect = Rect -> RGB -> IO ()

type RectFiller = FillRect -> IO ()

type ConfigDrawer = Config -> DrawLine -> IO [Button]

drawNothing :: (Drawer d) => d -> IO ()
drawNothing _ = return ()

class Drawer d where
    drawLine :: (Pt, Pt) -> d -> IO ()
    config :: d -> Config

drawRect :: (Drawer d) => Rect -> d -> IO ()
drawRect (Rect (Pt l b) (Pt r t)) d = do
    _ <- drawLine (Pt l b, Pt r b) d
    _ <- drawLine (Pt r b, Pt r t) d
    _ <- drawLine (Pt r t, Pt l t) d
    _ <- drawLine (Pt l t, Pt l b) d
    return ()

fillRect :: RGB -> Rect -> FillRect -> IO ()
fillRect c r fr = fr r c

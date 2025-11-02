module CW.UI where

import CW.UI.Pt (Pt (..))
import CW.UI.RGB (RGB (..))
import CW.UI.Rect (Rect (..))
import CW.UI.Screen (Config)

type DrawLine = (Pt, Pt) -> IO ()

drawNothing :: (Drawer d) => d -> IO ()
drawNothing _ = return ()

class Drawer d where
    drawLine :: (Pt, Pt) -> d -> IO ()
    config :: d -> Config
    drawRect :: Rect -> d -> IO ()
    drawRect (Rect (Pt l b) (Pt r t)) d = do
        _ <- drawLine (Pt l b, Pt r b) d
        _ <- drawLine (Pt r b, Pt r t) d
        _ <- drawLine (Pt r t, Pt l t) d
        _ <- drawLine (Pt l t, Pt l b) d
        return ()
    fillRect :: RGB -> Rect -> d -> IO ()

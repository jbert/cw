module CW.UI where

import CW.UI.Circle (Circle (..))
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
    drawCircle :: Circle -> d -> IO ()
    drawCircle (Circle (Pt x y) r) d = do
        let numSteps = 20.0
        let step = 2 * pi / numSteps
        let steps = [0, step .. 2 * pi]
        let xs = map ((+ x) . (* r) . cos) steps
        let ys = map ((+ y) . (* r) . sin) steps
        let pts = zipWith Pt xs ys
        mapM_ (`drawLine` d) $ zip pts (tail pts)

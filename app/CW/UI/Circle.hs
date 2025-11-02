module CW.UI.Circle where

import qualified CW.UI as UI
import CW.UI.Pt (Pt (..))

data Circle = Circle {centre :: Pt, radius :: Double}

drawCircle :: (UI.Drawer d) => Circle -> d -> IO ()
drawCircle (Circle (Pt x y) r) d = do
    let numSteps = 20.0
    let step = 2 * pi / numSteps
    let steps = [0, step .. 2 * pi]
    let xs = map ((+ x) . (* r) . cos) steps
    let ys = map ((+ y) . (* r) . sin) steps
    let pts = zipWith Pt xs ys
    mapM_ (`UI.drawLine` d) $ zip pts (tail pts)

mk :: Pt -> Double -> Circle
mk = Circle

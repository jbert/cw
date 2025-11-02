module CW.UI.Circle where

import CW.UI.Pt (Pt (..))

data Circle = Circle {centre :: Pt, radius :: Double}

mk :: Pt -> Double -> Circle
mk = Circle

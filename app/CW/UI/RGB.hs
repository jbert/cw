module CW.UI.RGB where

data RGB = RGB Double Double Double
    deriving (Show, Eq, Ord)

scale :: Double -> RGB -> RGB
scale sc (RGB r g b) = RGB (s r) (s g) (s b)
  where
    s c = min 1.0 (c * sc)

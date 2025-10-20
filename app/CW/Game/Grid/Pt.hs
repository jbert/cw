module CW.Game.Grid.Pt where

data Pt = Pt Int Int
    deriving (Show, Eq, Ord)

zero :: Pt
zero = Pt 0 0

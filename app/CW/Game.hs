module CW.Game where

import CW.UI.Pt (Pt (..))
import qualified CW.UI.Pt as Pt

data Building = Relay {at :: Pt} | Blaster {at :: Pt}
    deriving (Show, Eq)

-- Avoid a Maybe Pt by having zeros of the buildings
relayZero :: Building
relayZero = Relay Pt.zero
blasterZero :: Building
blasterZero = Blaster Pt.zero

data State = State
    { ticks :: Integer
    , shouldQuit :: Bool
    , buildings :: [Building]
    , buildingMode :: Building
    }
    deriving (Show)

inGrid :: Pt -> Bool
inGrid (Pt x y) = and [0 <= x, x <= 1.0, 0 <= y, y <= 1.0]

addBuilding :: State -> Pt -> State
addBuilding s p
    | inGrid p = s{buildings = newBuilding : buildings s}
    | otherwise = s
  where
    newBuilding = (buildingMode s){at = p}

initialState :: State
initialState = State 0 False [] (Relay Pt.zero)

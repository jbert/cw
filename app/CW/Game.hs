module CW.Game where

import CW.Game.Building (Building)
import qualified CW.Game.Building as Building
import CW.Game.Grid (Grid)
import qualified CW.Game.Grid as Grid
import qualified CW.UI.Pt as UI.Pt

data State = State
    { ticks :: Integer
    , shouldQuit :: Bool
    , buildingGrid :: Grid Building
    , buildingMode :: Building
    }
    deriving (Show)

addBuilding :: State -> UI.Pt.Pt -> State
addBuilding s p = case mgp of
    (Just gp) -> s{buildingGrid = Grid.set grid gp newBuilding}
      where
        newBuilding = buildingMode s
    Nothing -> s
  where
    grid = buildingGrid s
    mgp = Grid.snap grid p

initialState :: Double -> State
initialState w = State 0 False (Grid.mk w) Building.Relay

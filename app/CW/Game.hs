module CW.Game where

import CW.Game.Building (Building)
import qualified CW.Game.Building as Building
import CW.Game.Grid (Grid)
import qualified CW.Game.Grid as Grid
import qualified CW.UI.Pt as UI.Pt

data State = State
    { ticks :: Integer
    , shouldQuit :: Bool
    , buildingGrid :: Grid
    , buildingMode :: Building
    }
    deriving (Show)

addBuilding :: State -> UI.Pt.Pt -> State
addBuilding s p = case mgp of
    (Just gp) -> s{buildingGrid = Grid.set grid gp newBuilding}
      where
        newBuilding = (buildingMode s){Building.at = gp}
    Nothing -> s
  where
    grid = buildingGrid s
    mgp = Grid.snap grid p

initialState :: State
initialState = State 0 False Grid.empty Building.relayZero

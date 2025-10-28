module CW.Game.Map where

import CW.Game.HeightMap (HeightMap)
import qualified CW.Game.HeightMap as HeightMap
import CW.UI.Pt (Pt)
import qualified CW.UI.Pt as Pt

data Map = Map
    { heightMap :: HeightMap
    , slimeSources :: [Pt]
    }
    deriving (Show)

circle :: Double -> Map
circle buildingGridWidth =
    Map
        { heightMap = HeightMap.island buildingGridWidth
        , slimeSources =
            [ Pt.mk 0 0
            , Pt.mk 1 0
            , Pt.mk 0 1
            , Pt.mk 1 1
            ]
        }

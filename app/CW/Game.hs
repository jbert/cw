module CW.Game where

import CW.UI.Pt (Pt)

data Building = Relay | Blaster
    deriving (Show, Eq)

data State = State
    { ticks :: Integer
    , shouldQuit :: Bool
    , lastClick :: Maybe Pt
    , buildingMode :: Building
    }
    deriving (Show)

initialState :: State
initialState = State 0 False Nothing Relay

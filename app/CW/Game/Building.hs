module CW.Game.Building where

import CW.Game.Grid.Pt (Pt (..))
import qualified CW.Game.Grid.Pt as Pt

data Building = Relay {at :: Pt} | Blaster {at :: Pt}
    deriving (Show, Eq)

-- Avoid a Maybe Pt by having zeros of the buildings
relayZero :: Building
relayZero = Relay Pt.zero
blasterZero :: Building
blasterZero = Blaster Pt.zero

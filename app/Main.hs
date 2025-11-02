module Main where

import Control.Concurrent
import Control.Monad.State

-- import qualified System.Random as Random

import qualified CW.Game as Game
import qualified CW.Game.Building as Building

import qualified CW.Game.HeightMap as HeightMap

import qualified CW.SDL as SDL
import CW.Scene (Scene)
import qualified CW.Scene as Scene
import qualified CW.UI as UI
import CW.UI.Input (Input (..))

tick :: StateT Game.State IO ()
tick = do
    gs <- get
    put gs{Game.ticks = succ $ Game.ticks gs}

handleInput :: Input -> StateT Game.State IO ()
handleInput Quit = do
    modify (\s -> s{Game.shouldQuit = True})
handleInput (Mouse p) = do
    modify (`Game.addBuilding` p)
handleInput ButtonCircle = do
    modify (\s -> s{Game.buildingMode = Building.Relay})
handleInput ButtonSquare = do
    modify (\s -> s{Game.buildingMode = Building.Blaster})
handleInput ButtonSpace = do
    modify (\s -> s{Game.buildingMode = Building.None})

handleInputs :: Chan [Input] -> StateT Game.State IO ()
handleInputs inputChan = do
    inputs <- liftIO $ readChan inputChan
    mapM_ handleInput inputs

buttonInputs :: [(Char, Input)]
buttonInputs =
    [ ('1', ButtonCircle)
    , ('2', ButtonSquare)
    , (' ', ButtonSpace)
    ]

buildingGridWidth :: Double
buildingGridWidth = 0.01

-- buildingGridWidth = 0.005

-- buildingGridWidth = 0.05

heightmapGridWidth :: Double
heightmapGridWidth = buildingGridWidth / 2

gameLoop :: (UI.Drawer d) => Chan (Maybe (Scene d)) -> Chan [Input] -> StateT Game.State IO ()
gameLoop sceneChan inputChan = do
    tick
    gs <- get
    let scene = Scene.mk buildingGridWidth buttonInputs gs
    liftIO $ writeChan sceneChan scene
    handleInputs inputChan
    liftIO $ threadDelay (20 * 1000)
    -- We rely on sending 'Nothing' on sceneChan for exit
    gameLoop sceneChan inputChan

gameMain :: (UI.Drawer d) => Chan (Maybe (Scene d)) -> Chan [Input] -> IO ()
gameMain sceneChan inputChan = do
    -- let hm = HeightMap.mk heightmapGridWidth
    let
        -- seed = 4321
        -- g = Random.mkStdGen seed
        -- hm = HeightMap.perlin g buildingGridWidth 10
        hm = HeightMap.island buildingGridWidth
        initialState = Game.mk buildingGridWidth hm
    gs <- execStateT (gameLoop sceneChan inputChan) initialState
    print gs
    return ()

main :: IO ()
main = do
    sceneChan <- newChan
    inputChan <- newChan
    _ <- forkIO $ gameMain sceneChan inputChan
    -- Have sdl be the primary thread so it can exit on keypress
    SDL.sdlMain sceneChan inputChan

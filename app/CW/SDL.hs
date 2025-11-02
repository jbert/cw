{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

module CW.SDL where

import Control.Concurrent
import Control.Monad.Reader
import qualified Data.Maybe as Maybe
import qualified Data.Text as Text
import Foreign.C.Types
import GHC.Int
import GHC.Word
import qualified SDL
import qualified SDL.Font as TTF

import CW.SDL.KeyMap (KeyMap)
import qualified CW.SDL.KeyMap as KeyMap
import CW.Scene (Scene)
import qualified CW.Scene as Scene
import qualified CW.UI as UI
import CW.UI.Button (Button)
import CW.UI.Input (Input (..))
import CW.UI.Pt (Pt (..))
import CW.UI.RGB (RGB (..))
import CW.UI.Rect (Rect (..))
import CW.UI.RegionMap (RegionMap)
import qualified CW.UI.RegionMap as RegionMap
import CW.UI.Screen (Config (..))

data SDLDrawer = SDLDrawer {config :: Config, renderer :: SDL.Renderer}

instance UI.Drawer SDLDrawer where
    drawLine (fr, to) sdld = do
        let conf = config sdld
        let r = renderer sdld
        drawLine conf r (fr, to)
    config = config
    fillRect rgb rect sdld = do
        let conf = config sdld
        let r = renderer sdld
        fillRect conf r rect rgb
    drawRect rect sdld = do
        let conf = config sdld
        let r = renderer sdld
        let sdlRect = runReader (toSDLRect rect) conf
        SDL.drawRect r (Just sdlRect)

toSDLV2 :: (MonadReader Config m) => Pt -> m (SDL.V2 CInt)
toSDLV2 (Pt px py) = do
    h <- asks height
    let x = px * fromIntegral h
        y = py * fromIntegral h
        rx = round x :: Integer
        ry = round y :: Integer
    return $ SDL.V2 (fromIntegral rx) (fromIntegral ry)

toSDL :: (MonadReader Config m) => Pt -> m (SDL.Point SDL.V2 CInt)
toSDL p = do
    sp <- toSDLV2 p
    return $ SDL.P sp

toSDLRect :: (MonadReader Config m) => Rect -> m (SDL.Rectangle CInt)
toSDLRect (Rect bl@(Pt l b) (Pt r t)) = do
    sdlBL <- toSDLV2 bl
    let w = r - l
    let h = t - b
    wh <- toSDLV2 (Pt w h)
    return $ SDL.Rectangle (SDL.P sdlBL) wh

toSDLColour :: RGB -> SDL.V4 Word8
toSDLColour (RGB r g b) = SDL.V4 (toInt r) (toInt g) (toInt b) 255
  where
    toInt x = round (x * 255)

fromSDL :: (MonadReader Config m) => SDL.Point SDL.V2 GHC.Int.Int32 -> m Pt
fromSDL (SDL.P (SDL.V2 x y)) = do
    h <- asks height
    let
        px = fromIntegral x / fromIntegral h
        py = fromIntegral y / fromIntegral h
    return $ Pt px py

eventToInput :: (MonadReader Config m) => KeyMap -> SDL.EventPayload -> m (Maybe Input)
eventToInput km (SDL.KeyboardEvent (SDL.KeyboardEventData _ SDL.Pressed _ keySym)) =
    return $ KeyMap.lookup km (SDL.keysymKeycode keySym)
eventToInput _ (SDL.MouseButtonEvent (SDL.MouseButtonEventData (Just _) SDL.Pressed _ _ _ pos)) = do
    p <- fromSDL pos
    return $ Just $ Mouse p
eventToInput _ _ = return Nothing

findButtons :: RegionMap -> [Input] -> [Input]
findButtons rm (i@(Mouse p) : rest) =
    (if null buttonInputs then [i] else buttonInputs) ++ findButtons rm rest
  where
    buttonInputs = RegionMap.find rm p
findButtons rm (i : rest) = i : findButtons rm rest
findButtons _ [] = []

drawLine :: Config -> SDL.Renderer -> (Pt, Pt) -> IO ()
drawLine conf r (p1, p2) = do
    sp1 <- runReaderT (toSDL p1) conf
    sp2 <- runReaderT (toSDL p2) conf
    SDL.drawLine r sp1 sp2

fillRect :: Config -> SDL.Renderer -> Rect -> RGB -> IO ()
fillRect conf r rect rgb = do
    let sdlRect = runReader (toSDLRect rect) conf
    let sdlColour = toSDLColour rgb
    SDL.rendererDrawColor r SDL.$= sdlColour
    let fg = fgColour conf
    SDL.fillRect r (Just sdlRect)
    SDL.rendererDrawColor r SDL.$= fg

drawScene :: (MonadIO m, MonadReader Config m) => SDL.Renderer -> Scene SDLDrawer -> m [Button]
drawScene r scene = do
    bg <- asks bgColour
    fg <- asks fgColour
    fnt <- asks font
    conf <- ask
    let sdld = SDLDrawer conf r

    SDL.rendererDrawColor r SDL.$= bg
    SDL.clear r
    SDL.rendererDrawColor r SDL.$= fg

    buttons <- liftIO $ Scene.buttonConfDrawables scene sdld
    -- liftIO $ mapM_ (\fr -> fr (fillRect conf r)) (Scene.rectFillables scene)
    liftIO $ mapM_ (\d -> d sdld) $ Scene.drawables scene
    -- let buttons = concat buttons'

    surface <- TTF.solid fnt fg $ Text.pack $ show (Scene.ticks scene)
    texture <- SDL.createTextureFromSurface r surface
    bl <- toSDL (Pt 0.1 0.1)
    tr <- toSDLV2 (Pt 0.4 0.1)
    let dstRect = SDL.Rectangle bl tr
    SDL.copy r texture Nothing (Just dstRect)
    SDL.freeSurface surface

    SDL.present r
    return buttons

sdlLoop :: (MonadIO m, MonadReader Config m) => SDL.Renderer -> Chan (Maybe (Scene SDLDrawer)) -> Chan [Input] -> m ()
sdlLoop r sceneChan inputChan = do
    events <- SDL.pollEvents

    msc <- liftIO $ readChan sceneChan
    case msc of
        Just sc -> do
            buttons <- drawScene r sc
            let rm = RegionMap.fromButtons buttons
            let km = KeyMap.fromButtons buttons
            minputs <- mapM (eventToInput km . SDL.eventPayload) events
            let inputs = Maybe.catMaybes minputs
            let inputs' = findButtons rm inputs
            liftIO $ writeChan inputChan inputs'
            sdlLoop r sceneChan inputChan
        Nothing -> return ()

sdlMain :: Chan (Maybe (Scene SDLDrawer)) -> Chan [Input] -> IO ()
sdlMain sceneChan inputChan = do
    SDL.initializeAll
    TTF.initialize

    fnt <- TTF.load "DejaVuSans.ttf" 48

    let conf =
            Config
                { width = 1024
                , height = 768
                , name = "CW"
                , font = fnt
                , bgColour = SDL.V4 0 0 255 255
                , fgColour = SDL.V4 0 255 0 0
                }
    window <-
        SDL.createWindow
            (name conf)
            SDL.defaultWindow{SDL.windowInitialSize = SDL.V2 (fromIntegral $ width conf) (fromIntegral $ height conf)}
    r <- SDL.createRenderer window (-1) SDL.defaultRenderer

    _ <- runReaderT (sdlLoop r sceneChan inputChan) conf
    TTF.free fnt
    SDL.destroyWindow window

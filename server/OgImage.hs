{-# LANGUAGE TemplateHaskell #-}

{-| Render the Open Graph share image.

The background is a 1200x630 PNG with a clock face, embedded in the
binary at compile time. The current time is drawn over it as two hands, using
the same geometry as the clock in the site's SVG.
-}
module OgImage (
    OgBackground,
    ogBackground,
    renderOg,
) where

import Codec.Picture (
    Image,
    PixelRGB8 (..),
    PixelRGBA8 (..),
    convertRGB8,
    decodePng,
    encodePng,
    generateImage,
    pixelAt,
 )
import Data.ByteString.Lazy (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Word (Word8)
import Embed (embedFile)
import Graphics.Rasterific (
    Cap (CapStraight),
    Drawing,
    Join (JoinMiter),
    Point,
    V2 (V2),
    line,
    renderDrawing,
    stroke,
    withTexture,
 )
import Graphics.Rasterific.Texture (uniformTexture)


newtype OgBackground = OgBackground (Image PixelRGB8)


-- | The background PNG, embedded at compile time.
ogBackgroundPng :: ByteString
ogBackgroundPng =
    $(embedFile "assets/img/og-background.png")


{-| The decoded background. Decoding can't fail in practice, since the PNG is
part of the build, so a failure is a programmer error.
-}
ogBackground :: OgBackground
ogBackground =
    either (error . decodeBackgroundError) (OgBackground . convertRGB8) $
        decodePng (LBS.toStrict ogBackgroundPng)
    where
        decodeBackgroundError reason =
            "Couldn't decode the embedded Open Graph background: " <> reason


-- | Background image size.
imageWidthPx :: Int
imageWidthPx = 1200


imageHeightPx :: Int
imageHeightPx = 630


-- | Pixels per SVG viewBox unit (the 248 px clock over 100 units).
unit :: Float
unit = 2.48


-- | Center of the clock face in pixels.
clockCenter :: Point
clockCenter = V2 180 252


-- | Clock hand color.
handColor :: PixelRGBA8
handColor = PixelRGBA8 0x26 0x26 0x26 0xFF


-- | Clock hand stroke width in pixels.
handWidth :: Float
handWidth = 2.48


-- | Render the share image for the given hour (0-23) and minute (0-59).
renderOg :: OgBackground -> Int -> Int -> LBS.ByteString
renderOg (OgBackground background) hour minute =
    encodePng $ composite background hands
    where
        hands =
            renderDrawing imageWidthPx imageHeightPx transparent $
                withTexture (uniformTexture handColor) (drawHands hour minute)
        transparent = PixelRGBA8 0 0 0 0


-- | Blend the rendered hands onto the background image.
composite :: Image PixelRGB8 -> Image PixelRGBA8 -> Image PixelRGB8
composite background hands =
    generateImage
        (\x y -> blend (pixelAt background x y) (pixelAt hands x y))
        imageWidthPx
        imageHeightPx


-- | Blend a hand pixel over a background pixel.
blend :: PixelRGB8 -> PixelRGBA8 -> PixelRGB8
blend (PixelRGB8 br bg bb) (PixelRGBA8 hr hg hb ha)
    | ha == 0 = PixelRGB8 br bg bb
    | otherwise =
        PixelRGB8
            (blendChannel hr br ha)
            (blendChannel hg bg ha)
            (blendChannel hb bb ha)


blendChannel :: Word8 -> Word8 -> Word8 -> Word8
blendChannel foreground background alpha =
    fromIntegral $
        (foregroundValue * alphaValue + backgroundValue * (255 - alphaValue) + 127) `div` 255
    where
        foregroundValue = fromIntegral foreground :: Int
        backgroundValue = fromIntegral background :: Int
        alphaValue = fromIntegral alpha :: Int


drawHands :: Int -> Int -> Drawing PixelRGBA8 ()
drawHands hour minute =
    drawHand hourTurns 26
        >> drawHand minuteTurns 38
    where
        hourTurns =
            fromIntegral (hour `mod` 12) / 12 + fromIntegral minute / 720
        minuteTurns = fromIntegral minute / 60


-- | Draw a hand from 5 units behind the center to the given tip radius.
drawHand :: Float -> Float -> Drawing PixelRGBA8 ()
drawHand turns tipRadius =
    stroke handWidth (JoinMiter 0) (CapStraight 0, CapStraight 0) $
        line (handPoint turns (-5)) (handPoint turns tipRadius)


-- | A point on a hand. Turns go clockwise from 12 o'clock.
handPoint :: Float -> Float -> Point
handPoint turns radius =
    V2
        (centerX + radius * unit * cos angle)
        (centerY + radius * unit * sin angle)
    where
        angle = 2 * pi * (turns - 0.25)
        V2 centerX centerY = clockCenter

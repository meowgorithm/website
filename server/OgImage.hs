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

import Clock (drawRadialLine, handLines)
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
    Drawing,
    Point,
    V2 (V2),
    renderDrawing,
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
handColor = PixelRGBA8 0x24 0x26 0x29 0xFF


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
    mapM_ (drawRadialLine clockCenter unit handWidth) (handLines hour minute)

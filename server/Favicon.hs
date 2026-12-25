{-# LANGUAGE OverloadedStrings #-}

{-| Render the clock favicon.

The favicon is the site's clock with reversed colors: a dark face, light
marks and light hands, drawn bold, with no second hand. The hands show the
given time, using the same geometry as the static favicon in @public/@.
-}
module Favicon (
    renderFaviconPng,
    renderFaviconSvg,
) where

import Clock (
    RadialLine (..),
    drawRadialLine,
    handLines,
    markLines,
    polarPoint,
 )
import Codec.Picture (PixelRGBA8 (..), encodePng)
import Data.ByteString.Lazy (ByteString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Graphics.Rasterific (
    V2 (V2),
    circle,
    fill,
    renderDrawing,
    withTexture,
 )
import Graphics.Rasterific.Texture (uniformTexture)
import Text.Printf (printf)


-- | Center of the clock face, in viewBox units.
center :: Double
center = 50


-- SVG

-- | Render the favicon as SVG for the given hour (0-23) and minute (0-59).
renderFaviconSvg :: Int -> Int -> ByteString
renderFaviconSvg hour minute =
    TLE.encodeUtf8
        $ TL.fromStrict
        $ T.concat
        $ header <> map svgLine (markLines <> handLines hour minute) <> ["</svg>"]
    where
        header =
            [ "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 100 100\">"
            , "<circle cx=\"50\" cy=\"50\" r=\"50\" fill=\"#242629\"/>"
            ]


svgLine :: RadialLine Double -> Text
svgLine radialLine =
    T.concat
        [ "<line x1=\""
        , coord x1
        , "\" y1=\""
        , coord y1
        , "\" x2=\""
        , coord x2
        , "\" y2=\""
        , coord y2
        , "\" stroke=\"#ffffff\" stroke-width=\"4\" stroke-linecap=\"butt\"/>"
        ]
    where
        (x1, y1) = radialPoint (lineStart radialLine) (lineTurns radialLine)
        (x2, y2) = radialPoint (lineEnd radialLine) (lineTurns radialLine)


radialPoint :: Double -> Double -> (Double, Double)
radialPoint radius turns =
    ( center + x
    , center + y
    )
    where
        (x, y) = polarPoint radius turns


coord :: Double -> Text
coord = T.pack . printf "%.3f"


-- PNG

-- | Size of the PNG favicon, in pixels.
pngSizePx :: Int
pngSizePx = 32


-- | Pixels per viewBox unit.
pngUnit :: Float
pngUnit = fromIntegral pngSizePx / 100


-- | Render the favicon as a 32x32 PNG for the given hour (0-23) and minute (0-59).
renderFaviconPng :: Int -> Int -> ByteString
renderFaviconPng hour minute =
    encodePng
        $ renderDrawing pngSizePx pngSizePx (PixelRGBA8 0 0 0 0)
        $ withTexture (uniformTexture faceColor) (fill $ circle (fmap realToFrac pngCenter) (realToFrac center * pngUnit))
            >> withTexture
                (uniformTexture inkColor)
                (mapM_ (drawRadialLine pngCenter pngUnit (strokeWidth * pngUnit)) (markLines <> handLines hour minute))


-- | Center of the clock face, in pixels.
pngCenter :: V2 Double
pngCenter =
    V2
        (realToFrac center * realToFrac pngUnit)
        (realToFrac center * realToFrac pngUnit)


faceColor :: PixelRGBA8
faceColor = PixelRGBA8 0x24 0x26 0x29 0xFF


inkColor :: PixelRGBA8
inkColor = PixelRGBA8 0xFF 0xFF 0xFF 0xFF


-- | Stroke width of the marks and hands, in viewBox units.
strokeWidth :: Float
strokeWidth = 4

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

import Codec.Picture (PixelRGBA8 (..), encodePng)
import Data.ByteString.Lazy (ByteString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Graphics.Rasterific (
    Cap (CapStraight),
    Drawing,
    Join (JoinMiter),
    V2 (V2),
    circle,
    fill,
    line,
    renderDrawing,
    stroke,
    withTexture,
 )
import Graphics.Rasterific.Texture (uniformTexture)
import Text.Printf (printf)


-- | A line along a radius, in viewBox units and turns clockwise from 12.
data RadialLine = RadialLine
    { lineStart :: Double
    , lineEnd :: Double
    , lineTurns :: Double
    }


-- | Center of the clock face, in viewBox units.
center :: Double
center = 50


-- | A point on a radial line. Turns go clockwise from 12 o'clock.
radialPoint :: Double -> Double -> (Double, Double)
radialPoint radius turns =
    ( center + radius * cos angle
    , center + radius * sin angle
    )
    where
        angle = 2 * pi * (turns - 0.25)


-- | The twelve hour marks.
markLines :: [RadialLine]
markLines =
    map (\n -> RadialLine 27 45 (n / 12)) [1 .. 12]


-- | The hour and minute hands for a time.
handLines :: Int -> Int -> [RadialLine]
handLines hour minute =
    [ RadialLine (-5) 26 hourTurns
    , RadialLine (-5) 38 minuteTurns
    ]
    where
        hourTurns =
            fromIntegral (hour `mod` 12) / 12 + fromIntegral minute / 720
        minuteTurns = fromIntegral minute / 60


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


svgLine :: RadialLine -> Text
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
        $ withTexture (uniformTexture faceColor) (fill $ circle pngCenter (realToFrac center * pngUnit))
            >> withTexture
                (uniformTexture inkColor)
                (mapM_ drawRadialLine (markLines <> handLines hour minute))


pngCenter :: V2 Float
pngCenter = V2 (realToFrac center * pngUnit) (realToFrac center * pngUnit)


faceColor :: PixelRGBA8
faceColor = PixelRGBA8 0x24 0x26 0x29 0xFF


inkColor :: PixelRGBA8
inkColor = PixelRGBA8 0xFF 0xFF 0xFF 0xFF


-- | Stroke width of the marks and hands, in viewBox units.
strokeWidth :: Float
strokeWidth = 4


drawRadialLine :: RadialLine -> Drawing PixelRGBA8 ()
drawRadialLine radialLine =
    stroke (strokeWidth * pngUnit) (JoinMiter 0) (CapStraight 0, CapStraight 0) $
        line
            (pngPoint (lineStart radialLine) (lineTurns radialLine))
            (pngPoint (lineEnd radialLine) (lineTurns radialLine))


pngPoint :: Double -> Double -> V2 Float
pngPoint radius turns =
    V2 (realToFrac x * pngUnit) (realToFrac y * pngUnit)
    where
        (x, y) = radialPoint radius turns

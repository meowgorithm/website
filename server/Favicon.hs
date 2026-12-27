{-# LANGUAGE OverloadedStrings #-}

{-| Render the clock favicon.

The favicon is the site's clock with reversed colors: a dark face, light
marks and light hands, drawn bold, with no second hand. The hands show the
given time, using the same geometry as the static favicon in @public/@.

The home-screen icon draws the same clock inside an iOS-style squircle.
-}
module Favicon (
    renderAppleTouchIconPng,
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
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Graphics.Rasterific (
    V2 (V2),
    circle,
    fill,
    polygon,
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


-- Apple touch icon

{-| Render the home-screen icon as a PNG of the given size, for the given
hour (0-23) and minute (0-59).

The face is a full-bleed squircle in the favicon's colors, with transparent
corners. The hour marks follow a contour inset from the squircle edge by the
same distance everywhere, like the marks of a 1950s clock, and the hands are
those of the favicon.
-}
renderAppleTouchIconPng :: Int -> Int -> Int -> ByteString
renderAppleTouchIconPng sizePx hour minute =
    encodePng
        $ renderDrawing sizePx sizePx (PixelRGBA8 0 0 0 0)
        $ withTexture (uniformTexture faceColor) (fill $ polygon $ squirclePoints sizePx)
            >> withTexture
                (uniformTexture inkColor)
                ( mapM_ (fill . polygon . map toPixel) (map (contourMarkShape contour) [0 .. 11])
                    >> mapM_ (drawRadialLine iconCenter unit (strokeWidth * unit)) (handLines hour minute)
                )
    where
        unit = fromIntegral sizePx / 100
        iconCenter = V2 half half
        half = fromIntegral sizePx / 2 :: Double
        contour = insetContourPoints
        toPixel (x, y) =
            V2
                (realToFrac $ (center + x) * realToFrac unit)
                (realToFrac $ (center + y) * realToFrac unit)


-- | Exponent of the superellipse that forms the squircle.
squircleExponent :: Double
squircleExponent = 5


{-| Points along a superellipse |x|^n + |y|^n = 1 that spans the icon, an
approximation of the iOS continuous-corner squircle.
-}
squirclePoints :: Int -> [V2 Float]
squirclePoints sizePx =
    map point [0 .. steps - 1]
    where
        steps = 720 :: Int
        radius = fromIntegral sizePx / 2 :: Double
        point i =
            V2
                (realToFrac $ radius + radius * signed (cos t))
                (realToFrac $ radius + radius * signed (sin t))
            where
                t = 2 * pi * fromIntegral i / fromIntegral steps
        signed v = signum v * abs v ** (2 / squircleExponent)


-- | Distance from the squircle edge to the outer end of each mark, in viewBox units.
markInset :: Double
markInset = 4.5


-- | Length of the marks at 12, 3, 6 and 9, in viewBox units, matching the favicon.
markLength :: Double
markLength = 18


{-| Radius of the circle, in viewBox units, on which the inner ends of all
marks stop. It is set so the marks at 12, 3, 6 and 9 keep 'markLength'.
-}
innerMarkRadius :: Double
innerMarkRadius = center - markInset - markLength


{-| The outline of one hour mark of the home-screen icon, in viewBox units
centered on the clock. The mark is the band of 'strokeWidth' along the ray
from the center at its hour. Its inner end is cut square across the ray on
the circle of radius 'innerMarkRadius', and its outer end follows the inset
contour, so it runs parallel to the squircle edge.
-}
contourMarkShape :: [(Double, Double)] -> Int -> [(Double, Double)]
contourMarkShape contour n =
    [add (scale innerMarkRadius along) (scale (-halfWidth) across)]
        <> outerEnd
        <> [add (scale innerMarkRadius along) (scale halfWidth across)]
    where
        turns = fromIntegral n / 12
        angle = 2 * pi * (turns - 0.25)
        along = (cos angle, sin angle)
        across = (-sin angle, cos angle)
        halfWidth = realToFrac strokeWidth / 2
        outerEnd =
            [outerHit (-halfWidth)]
                <> sortOn (`dot` across) (filter inBand contour)
                <> [outerHit halfWidth]
        inBand point =
            abs (point `dot` across) < halfWidth && point `dot` along > 0
        outerHit offset =
            farthest [hit | hit <- sideCrossings contour across offset, hit `dot` along > 0]
        farthest points =
            case sortOn (negate . (`dot` along)) points of
                point : _ -> point
                [] -> scale (center - markInset) along


-- | Points where the line at the given offset across a direction meets the contour.
sideCrossings :: [(Double, Double)] -> (Double, Double) -> Double -> [(Double, Double)]
sideCrossings contour across offset =
    [ add a (scale fraction (subtractPoints b a))
    | (a, b) <- zip contour (drop 1 contour <> take 1 contour)
    , let
        fa = a `dot` across - offset
    , let
        fb = b `dot` across - offset
    , (fa <= 0 && fb > 0) || (fb <= 0 && fa > 0)
    , let
        fraction = fa / (fa - fb)
    ]


dot :: (Double, Double) -> (Double, Double) -> Double
dot (x1, y1) (x2, y2) = x1 * x2 + y1 * y2


add :: (Double, Double) -> (Double, Double) -> (Double, Double)
add (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)


subtractPoints :: (Double, Double) -> (Double, Double) -> (Double, Double)
subtractPoints (x1, y1) (x2, y2) = (x1 - x2, y1 - y2)


scale :: Double -> (Double, Double) -> (Double, Double)
scale k (x, y) = (k * x, k * y)


-- | Number of samples taken along the squircle to build the inset contour.
contourSampleCount :: Int
contourSampleCount = 4096


{-| Points of the contour inset from the squircle edge by 'markInset',
measured along the inward normal, in viewBox units centered on the clock,
in order around the contour.
-}
insetContourPoints :: [(Double, Double)]
insetContourPoints =
    map sample [0 .. contourSampleCount - 1]
    where
        sample i =
            (ox, oy)
            where
                t = 2 * pi * fromIntegral i / fromIntegral contourSampleCount
                x = center * signed (cos t)
                y = center * signed (sin t)
                gx = signum x * abs x ** (squircleExponent - 1)
                gy = signum y * abs y ** (squircleExponent - 1)
                g = sqrt (gx * gx + gy * gy)
                ox = x - markInset * gx / g
                oy = y - markInset * gy / g
        signed v = signum v * abs v ** (2 / squircleExponent)

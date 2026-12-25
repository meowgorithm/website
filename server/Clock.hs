{-| Shared clock geometry and drawing.

The radial lines are in viewBox units with turns measured clockwise from
12 o'clock. The same geometry drives the SVG and PNG favicons and the
Open Graph image.
-}
module Clock (
    RadialLine (..),
    drawRadialLine,
    handLines,
    markLines,
    polarPoint,
) where

import Codec.Picture (PixelRGBA8)
import Graphics.Rasterific (
    Cap (CapStraight),
    Drawing,
    Join (JoinMiter),
    V2 (V2),
    line,
    stroke,
 )


-- | A line along a radius, in viewBox units and turns clockwise from 12.
data RadialLine a = RadialLine
    { lineStart :: a
    , lineEnd :: a
    , lineTurns :: a
    }


-- | The twelve hour marks.
markLines :: (RealFloat a) => [RadialLine a]
markLines =
    map (\n -> RadialLine 27 45 (fromIntegral n / 12)) [1 .. 12 :: Int]


-- | The hour and minute hands for a time.
handLines :: (RealFloat a) => Int -> Int -> [RadialLine a]
handLines hour minute =
    [ RadialLine (-5) 26 hourTurns
    , RadialLine (-5) 38 minuteTurns
    ]
    where
        hourTurns =
            fromIntegral (hour `mod` 12) / 12 + fromIntegral minute / 720
        minuteTurns = fromIntegral minute / 60


-- | Polar offset from the center for a radius and turns clockwise from 12.
polarPoint :: (RealFloat a) => a -> a -> (a, a)
polarPoint radius turns =
    ( radius * cos angle
    , radius * sin angle
    )
    where
        angle = 2 * pi * (turns - 0.25)


{-| Draw a radial line with the pixel center, pixels per viewBox unit, and
stroke width in pixels.
-}
drawRadialLine :: (RealFloat a) => V2 a -> Float -> Float -> RadialLine a -> Drawing PixelRGBA8 ()
drawRadialLine center scale strokeWidth radialLine =
    stroke strokeWidth (JoinMiter 0) (CapStraight 0, CapStraight 0) $
        line
            (point (lineStart radialLine))
            (point (lineEnd radialLine))
    where
        turns = lineTurns radialLine
        V2 centerX centerY = center
        point radius =
            let
                (x, y) = polarPoint (radius * realToFrac scale) turns
            in
                V2 (realToFrac (centerX + x)) (realToFrac (centerY + y))

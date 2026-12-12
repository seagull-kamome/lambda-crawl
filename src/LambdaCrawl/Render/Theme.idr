||| Colours of the first-person view and the automap.
|||
||| Everything that turns a surface or a map role into a terminal colour is
||| here, so a palette for terminals without TrueColor can be added later
||| without touching the rasterizer.
module LambdaCrawl.Render.Theme

import LambdaCrawl.Render.Raster
import TermUI.Style

%default total

||| Light falls off with distance; percent of full brightness per band.
light : Nat -> Int
light 0 = 100
light 1 = 70
light 2 = 48
light 3 = 32
light _ = 22

scaled : Int -> (Int, Int, Int) -> Color
scaled pct (r, g, b) = RGB (ch r) (ch g) (ch b)
  where
    ch : Int -> Bits8
    ch v = cast ((v * pct) `div` 100)

wall : Bool -> Part -> (Int, Int, Int)
wall _ Rim = (52, 46, 40)
wall _ DoorPanel = (150, 96, 48)
wall _ LockPanel = (98, 104, 118)
wall True Face = (176, 166, 146)
wall False Face = (134, 126, 110)

export
surfaceColor : Surface -> Color
surfaceColor (Ceil d) = scaled (light d) (40, 42, 58)
surfaceColor (Floor d) = scaled (light d) (96, 80, 62)
surfaceColor (Front d p) = scaled (light d) (wall True p)
surfaceColor (Side d p) = scaled (light d) (wall False p)
surfaceColor Void = RGB 0 0 0
surfaceColor (Paint c) = paint c
  where
    paint : Char -> Color
    paint 'g' = RGB 90 200 100
    paint 'G' = RGB 40 120 55
    paint 'w' = RGB 240 240 240
    paint 'k' = RGB 12 12 12
    paint 'b' = RGB 130 92 58
    paint 'r' = RGB 180 86 64
    paint 'p' = RGB 230 150 160
    paint 'y' = RGB 176 136 60
    paint 'W' = RGB 226 220 198
    paint 'v' = RGB 96 64 118
    paint 'V' = RGB 62 42 82
    paint 'z' = RGB 122 142 100
    paint 'c' = RGB 82 72 92
    paint 'o' = RGB 172 132 84
    paint _ = RGB 255 0 255

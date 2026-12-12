||| Colours of the first-person view and the automap.
|||
||| Everything that turns a surface into a terminal colour is here, and
||| `adapt` brings any colour down to the xterm 256-colour palette for
||| terminals without TrueColor.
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

-------------------------------------------------------------------------------
-- Terminals without TrueColor

public export
data ColorMode = TrueColor | Ansi256

public export
Eq ColorMode where
  TrueColor == TrueColor = True
  Ansi256 == Ansi256 = True
  _ == _ = False

public export
Show ColorMode where
  show TrueColor = "TrueColor"
  show Ansi256 = "Ansi256"

||| The six levels of each channel of the xterm colour cube.
cubeLevel : Int -> Int
cubeLevel 0 = 0
cubeLevel i = 55 + 40 * i

||| The nearest cube index of a channel value.
cubeIndex : Int -> Int
cubeIndex v = if v < 48 then 0 else if v < 115 then 1 else min 5 ((v - 35) `div` 40)

sq : Int -> Int
sq x = x * x

||| The nearest xterm colour: from the 6x6x6 cube (16..231) or the grey
||| ramp (232..255), whichever is closer.
export
to256 : (r, g, b : Int) -> Bits8
to256 r g b =
  let (ri, gi, bi) = (cubeIndex r, cubeIndex g, cubeIndex b)
      cubeDist = sq (cubeLevel ri - r) + sq (cubeLevel gi - g) + sq (cubeLevel bi - b)
      avg = (r + g + b) `div` 3
      gi' = max 0 (min 23 ((avg - 3) `div` 10))
      grey = 8 + 10 * gi'
      greyDist = sq (grey - r) + sq (grey - g) + sq (grey - b)
  in if greyDist < cubeDist then cast (232 + gi') else cast (16 + 36 * ri + 6 * gi + bi)

export
adapt : ColorMode -> Color -> Color
adapt Ansi256 (RGB r g b) = Indexed (to256 (cast r) (cast g) (cast b))
adapt _ c = c

||| A style with both colours adapted.
export
adaptStyle : ColorMode -> Style -> Style
adaptStyle m s = { fg $= adapt m, bg $= adapt m } s

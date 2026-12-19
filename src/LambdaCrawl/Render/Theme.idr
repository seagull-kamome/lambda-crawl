||| Colours of the first-person view and the automap.
|||
||| Everything that turns a surface into a terminal colour is here, and
||| `adapt` brings any colour down to the xterm 256-colour palette for
||| terminals without TrueColor.
module LambdaCrawl.Render.Theme

import LambdaCrawl.Core.Terrain
import LambdaCrawl.Core.Clock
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
wall _ SealPanel = (120, 70, 150)
wall True Face = (176, 166, 146)
wall False Face = (134, 126, 110)

||| Outdoors the light falls off more gently.
lightOut : Nat -> Int
lightOut 0 = 100
lightOut 1 = 86
lightOut 2 = 74
lightOut 3 = 64
lightOut _ = 56

||| A cheap, fixed speckle in 0..7 for pixel (x, y).
speckle : Int -> Int -> Int
speckle x y = (x * 37 + y * 91 + (x * y) `mod` 13) `mod` 8

shade : Int -> (Int, Int, Int) -> (Int, Int, Int)
shade pct (r, g, b) = ((r * pct) `div` 100, (g * pct) `div` 100, (b * pct) `div` 100)

||| The colour of a patch of ground at pixel (x, y).
groundRGB : Ground -> Int -> Int -> (Int, Int, Int)
groundRGB StoneFloor _ _ = (96, 80, 62)
groundRGB SandstoneFloor x y = if x `mod` 6 == 0 || y `mod` 4 == 0 then (118, 94, 62) else (150, 120, 80)
groundRGB Meadow x y = case speckle x y of
  0 => (112, 180, 80)
  1 => (52, 108, 44)
  _ => (72, 142, 60)
groundRGB ForestPath x y = case speckle x y of
  0 => (58, 98, 44)
  1 => (70, 60, 38)
  _ => (92, 80, 52)
groundRGB Boardwalk x y = if x `mod` 5 == 0 then (70, 50, 30) else (138, 102, 64)
groundRGB Sand x y = if (y + x `div` 6) `mod` 3 == 0 then (182, 156, 100) else (208, 184, 124)
groundRGB Road x y = case speckle x y of
  0 => (120, 100, 70)
  1 => (150, 130, 96)
  _ => (138, 116, 82)
groundRGB Snow x y = if speckle x y == 0 then (196, 206, 222) else (236, 240, 246)
groundRGB Marsh x y = case speckle x y of
  0 => (60, 96, 86)
  1 => (92, 112, 60)
  _ => (70, 90, 58)
groundRGB Cobble x y =
  if y `mod` 3 == 0 || (x + 2 * ((y `div` 3) `mod` 2)) `mod` 4 == 0 then (84, 82, 80) else (138, 134, 126)

||| White plaster between dark beams, under a red roof.
buildingRGB : Int -> Int -> (Int, Int, Int)
buildingRGB x y =
  if y < 8 then (if (x + y) `mod` 4 == 0 then (120, 40, 32) else (164, 60, 44))
  else if y == 8 || x `mod` 10 == 0 then (82, 56, 36) else (222, 214, 196)

||| The colour of a wall face at pixel (x, y), before shading.
barrierRGB : Barrier -> Int -> Int -> (Int, Int, Int)
barrierRGB StoneWall _ _ = (176, 166, 146)
barrierRGB SandstoneWall x y =
  if y `mod` 3 == 0 || (x + 3 * ((y `div` 3) `mod` 2)) `mod` 6 == 0 then (140, 108, 68) else (198, 162, 106)
barrierRGB Hedge x y = if speckle x y < 2 then (84, 152, 62) else (46, 104, 42)
barrierRGB Trees x y =
  if y < 19
     then case speckle x y of
            0 => (70, 140, 56)
            1 => (24, 68, 28)
            _ => (40, 102, 40)
     else if x `mod` 5 < 2 then (96, 64, 36) else (28, 58, 28)
barrierRGB DeepWater x y = if (x + 2 * y) `mod` 7 == 0 then (120, 168, 224) else (36, 78, 150)
barrierRGB Dune _ y = if y `mod` 4 == 0 then (160, 120, 72) else (192, 152, 94)
barrierRGB Mountain x y =
  if y < 12 && speckle x y > 1 then (222, 224, 232)
  else if speckle x y == 0 then (132, 122, 114) else (106, 98, 92)
barrierRGB Building x y = buildingRGB x y
barrierRGB Pines x y =
  if y < 19
     then if (x + y) `mod` 5 == 0 then (236, 240, 246) else if speckle x y == 0 then (40, 80, 64) else (24, 60, 48)
     else if x `mod` 5 < 2 then (88, 60, 36) else (232, 236, 242)
barrierRGB Reeds x y = if x `mod` 3 == 0 then (150, 150, 80) else if y < 10 then (122, 128, 66) else (64, 92, 54)

indoor : Barrier -> Bool
indoor StoneWall = True
indoor SandstoneWall = True
indoor _ = False

indoorGround : Ground -> Bool
indoorGround StoneFloor = True
indoorGround SandstoneFloor = True
indoorGround _ = False

lit : Bool -> Nat -> Int
lit True d = light d
lit False d = lightOut d

||| The rock dungeon keeps its own wall colours, panels and rims.
wallRGB : Bool -> Barrier -> Part -> Int -> Int -> (Int, Int, Int)
wallRGB facing StoneWall p _ _ = wall facing p
wallRGB _ _ DoorPanel _ _ = (150, 96, 48)
wallRGB _ _ LockPanel _ _ = (98, 104, 118)
wallRGB _ _ SealPanel _ _ = (120, 70, 150)
wallRGB facing k Rim x y = shade (if indoor k then 55 else 85) (barrierRGB k x y)
wallRGB facing k Face x y = if facing then barrierRGB k x y else shade 80 (barrierRGB k x y)

||| The sky, lighter towards the horizon.
skyRGB : Int -> (Int, Int, Int)
skyRGB y = (70 + 4 * y, 118 + 4 * y, 200 + 2 * y)

||| How bright the open air is, in percent.
dayLight : Phase -> Int
dayLight Dawn = 80
dayLight Day = 100
dayLight Dusk = 70
dayLight Night = 40

||| The sky at this time of day: orange at dawn, blue by day, red at dusk,
||| and at night deep blue with stars.
skyAt : Phase -> Int -> Int -> (Int, Int, Int)
skyAt Day _ y = skyRGB y
skyAt Dawn _ y = (190 + 2 * y, 120 + 4 * y, 100 + 4 * y)
skyAt Dusk _ y = (150 + 4 * y, 70 + 3 * y, 80 + 2 * y)
skyAt Night x y = if (x * 7 + y * 13) `mod` 37 == 0 then (220, 220, 236) else (10 + y, 14 + y, 40 + 2 * y)

||| Light at depth `d`, dimmed outdoors by the time of day.
litAt : Phase -> Bool -> Nat -> Int
litAt ph inside d = if inside then lit True d else (lit False d * dayLight ph) `div` 100

||| The colour of the surface at pixel (x, y) of the view, at this time of
||| day (`Day` underground).
export
surfaceColorAt : Phase -> Int -> Int -> Surface -> Color
surfaceColorAt _ _ _ (Ceil d _) = scaled (light d) (40, 42, 58)
surfaceColorAt ph x y Sky = scaled 100 (skyAt ph x y)
surfaceColorAt ph x y (Floor d g _) = scaled (litAt ph (indoorGround g) d) (groundRGB g x y)
surfaceColorAt ph x y (Front d k p _) = scaled (litAt ph (indoor k) d) (wallRGB True k p x y)
surfaceColorAt ph x y (Side d k p _) = scaled (litAt ph (indoor k) d) (wallRGB False k p x y)
surfaceColorAt _ _ _ Void = RGB 0 0 0
surfaceColorAt _ _ _ (Paint c) = paint c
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
    paint 'R' = RGB 196 44 36
    paint 'O' = RGB 244 160 44
    paint 'B' = RGB 164 190 228
    paint 's' = RGB 150 150 160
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

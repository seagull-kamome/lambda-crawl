||| Colours of the first-person view and the automap.
|||
||| Everything that turns a surface into a terminal colour is here, and
||| `adapt` brings any colour down to the xterm 256-colour palette for
||| terminals without TrueColor.
module LambdaCrawl.Render.Theme

import LambdaCrawl.Core.Terrain
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Clock
import LambdaCrawl.Render.Raster
import TermUI.Style
import Data.List

%default total

||| Light falls off with distance; percent of full brightness per band.
light : Nat -> Int
light 0 = 100
light 1 = 70
light 2 = 48
light 3 = 32
light _ = 22

||| Out of doors the air is clearer.
lightOut : Nat -> Int
lightOut 0 = 100
lightOut 1 = 86
lightOut 2 = 74
lightOut 3 = 64
lightOut _ = 56

||| The light at `dist` sixteenths of a cell, read from a table of light per
||| band between the bands' middles, so it falls off without steps.
export
lightAlong : Bool -> Int -> Int
lightAlong inside dist =
  let k = max 0 (dist - 8)
      d = cast {to = Nat} (k `div` 16)
      f = k `mod` 16
      t = if inside then light else lightOut
  in (t d * (16 - f) + t (S d) * f) `div` 16

||| One channel, 0 to 255, in steps of 4: neighbouring cells then more
||| often share a colour, and the terminal is sent fewer colour changes.
byte : Int -> Bits8
byte v = cast (max 0 (min 252 ((v + 2) `div` 4 * 4)))

rgb : (Int, Int, Int) -> Color
rgb (r, g, b) = RGB (byte r) (byte g) (byte b)

shade : Int -> (Int, Int, Int) -> (Int, Int, Int)
shade pct (r, g, b) = ((r * pct) `div` 100, (g * pct) `div` 100, (b * pct) `div` 100)

||| The frame round the 3D view, on its outermost pixels: lit along the
||| top and left, shaded along the bottom and right, as if set into the
||| screen.
export
frameAtIn : ViewSize -> Int -> Int -> Maybe Color
frameAtIn sz x y =
  if x == sz.w - 1 || y == sz.h - 1 then Just (rgb (22, 20, 18))
  else if x == 0 || y == 0 then Just (rgb (100, 92, 80))
  else Nothing

||| The frame at the base size.
export
frameAt : Int -> Int -> Maybe Color
frameAt = frameAtIn baseView

||| A colour darkened to `pct` per cent.
export
darken : Int -> Color -> Color
darken pct (RGB r g b) = rgb (shade pct (cast r, cast g, cast b))
darken _ c = c

||| `pct` percent of `a` and the rest of `b`.
mix : Int -> (Int, Int, Int) -> (Int, Int, Int) -> (Int, Int, Int)
mix pct (r, g, b) (r', g', b') =
  ((r * pct + r' * (100 - pct)) `div` 100, (g * pct + g' * (100 - pct)) `div` 100, (b * pct + b' * (100 - pct)) `div` 100)

||| A cheap, fixed speckle in 0..7 for (x, y).
speckle : Int -> Int -> Int
speckle x y = (x * 37 + y * 91 + (x * y) `mod` 13) `mod` 8

||| Whether this pixel holds a line that repeats every `n` along a
||| coordinate whose pixels span `step`: one pixel wide whatever the
||| distance.
onLine : Int -> Int -> Int -> Bool
onLine n step c = c `mod` n < step

||| Too fine to draw: a line every `n` that would fall on every other pixel
||| or closer.
tooFine : Int -> Int -> Bool
tooFine n step = 2 * step >= n

||| Courses of bricks: `courses` to a cell, `perCourse` bricks to a course,
||| every other course set off by half a brick.  `face` and `joint` are the
||| brick and the mortar.  Far away the joints go first, then the courses.
bricks : Int -> Int -> (Int, Int, Int) -> (Int, Int, Int) -> Spot -> (Int, Int, Int)
bricks courses perCourse face joint s =
  let ch = 64 `div` courses
      bw = 64 `div` perCourse
      c = s.v `div` ch
      off = if c `mod` 2 == 0 then 0 else bw `div` 2
  in if tooFine ch s.dv then face
     else if onLine ch s.dv s.v then joint
     else if tooFine bw s.du then face
     else if onLine bw s.du (s.u + off) then joint
     else face

||| Square slabs, `n` to a cell each way, with seams between.
slabs : Int -> (Int, Int, Int) -> (Int, Int, Int) -> Spot -> (Int, Int, Int)
slabs n face seam s =
  let w = 64 `div` n
  in if tooFine w s.du || tooFine w s.dv then face
     else if onLine w s.du s.u || onLine w s.dv s.v then seam
     else face

||| A speckle scaled to the surface: four texture units to a dot.  Far
||| away, where two dots across fall in a pixel, the plain colour.  (Along
||| the line of sight a floor is foreshortened anyway, so only `du` counts.)
speckleAt : Spot -> Int
speckleAt s = if s.du > 8 then 7 else speckle (s.u `div` 4) (s.v `div` 4)

||| The colour of a patch of ground.
groundRGB : Ground -> Spot -> (Int, Int, Int)
groundRGB StoneFloor s = slabs 2 (96, 80, 62) (64, 54, 42) s
groundRGB SandstoneFloor s = slabs 4 (150, 120, 80) (118, 94, 62) s
groundRGB Meadow s = case speckleAt s of
  0 => (112, 180, 80)
  1 => (52, 108, 44)
  _ => (72, 142, 60)
groundRGB ForestPath s = case speckleAt s of
  0 => (58, 98, 44)
  1 => (70, 60, 38)
  _ => (92, 80, 52)
groundRGB Boardwalk s = if not (tooFine 16 s.du) && onLine 16 s.du s.u then (70, 50, 30) else (138, 102, 64)
groundRGB Sand s = if not (tooFine 16 s.dv) && (s.v `div` 16 + s.u `div` 24) `mod` 3 == 0 then (182, 156, 100) else (208, 184, 124)
groundRGB Road s = case speckleAt s of
  0 => (120, 100, 70)
  1 => (150, 130, 96)
  _ => (138, 116, 82)
groundRGB Snow s = if speckleAt s == 0 then (196, 206, 222) else (236, 240, 246)
groundRGB Marsh s = case speckleAt s of
  0 => (60, 96, 86)
  1 => (92, 112, 60)
  _ => (70, 90, 58)
groundRGB Cobble s = bricks 2 4 (138, 134, 126) (84, 82, 80) s

||| White plaster between dark beams, under a red tiled roof.
buildingRGB : Spot -> (Int, Int, Int)
buildingRGB s =
  if s.v < 13 then (if not (tooFine 4 s.dv) && onLine 4 s.dv s.v then (120, 40, 32) else (164, 60, 44))
  else if onLine 13 s.dv (s.v - 13) && s.v < 13 + max 2 s.dv || onLine 16 s.du s.u then (82, 56, 36)
  else (222, 214, 196)

||| The colour of a wall face, before shading.
barrierRGB : Barrier -> Spot -> (Int, Int, Int)
barrierRGB StoneWall s = bricks 4 2 (176, 166, 146) (118, 110, 98) s
barrierRGB SandstoneWall s = bricks 3 2 (198, 162, 106) (140, 108, 68) s
barrierRGB Hedge s = if speckleAt s < 2 then (84, 152, 62) else (46, 104, 42)
barrierRGB Trees s =
  if s.v < 30
     then case speckleAt s of
            0 => (70, 140, 56)
            1 => (24, 68, 28)
            _ => (40, 102, 40)
     else if (s.u `div` 4) `mod` 4 < 2 then (96, 64, 36) else (28, 58, 28)
barrierRGB DeepWater s = if (s.u `div` 4 + 2 * (s.v `div` 4)) `mod` 7 == 0 && s.du <= 8 then (120, 168, 224) else (36, 78, 150)
barrierRGB Dune s = if (s.v `div` 6) `mod` 4 == 0 && s.dv <= 6 then (160, 120, 72) else (192, 152, 94)
barrierRGB Mountain s =
  if s.v < 19 && speckleAt s > 1 then (222, 224, 232)
  else if speckleAt s == 0 then (132, 122, 114) else (106, 98, 92)
barrierRGB Building s = buildingRGB s
barrierRGB Pines s =
  if s.v < 30
     then if (s.u `div` 4 + s.v `div` 4) `mod` 5 == 0 && s.du <= 8 then (236, 240, 246) else if speckleAt s == 0 then (40, 80, 64) else (24, 60, 48)
     else if (s.u `div` 4) `mod` 4 < 2 then (88, 60, 36) else (232, 236, 242)
barrierRGB Reeds s =
  if (s.u `div` 5) `mod` 3 == 0 && s.du <= 8 then (150, 150, 80) else if s.v < 16 then (122, 128, 66) else (64, 92, 54)

indoor : Barrier -> Bool
indoor StoneWall = True
indoor SandstoneWall = True
indoor _ = False

indoorGround : Ground -> Bool
indoorGround StoneFloor = True
indoorGround SandstoneFloor = True
indoorGround _ = False

||| Planks of a wooden door, the bands of an iron one, the seal's sigil.
panelRGB : Part -> Spot -> (Int, Int, Int)
panelRGB DoorPanel s = if not (tooFine 12 s.du) && onLine 12 s.du s.u then (104, 64, 32) else (150, 96, 48)
panelRGB LockPanel s =
  if not (tooFine 32 s.dv) && (s.v `mod` 32) `div` (max 1 s.dv) == 1 then (64, 68, 80) else (98, 104, 118)
panelRGB SealPanel s =
  let cu = s.u - 32
      cv = s.v - 40
  in if s.du <= 8 && abs (cu * cu + cv * cv - 196) < 60 then (196, 150, 230) else (120, 70, 150)
panelRGB _ _ = (0, 0, 0)

||| A wall facing the party or along the line of sight, before light.
wallRGB : Bool -> Barrier -> Part -> Spot -> (Int, Int, Int)
wallRGB facing k Rim s = shade (if indoor k then 45 else 85) (barrierRGB k s)
wallRGB facing k Face s = if facing then barrierRGB k s else shade 80 (barrierRGB k s)
wallRGB _ _ p s = panelRGB p s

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

||| The haze far ground fades into: the sky just above the horizon.
haze : Phase -> (Int, Int, Int)
haze ph = skyAt ph 1 (horizon - 1)

||| How the view is lit: the time of day (`Day` underground), and, under
||| ground, the colour of the light near the party, in percent of each
||| channel, and of the gloom it fades into.
public export
record Lighting where
  constructor MkLighting
  phase : Phase
  glow : (Int, Int, Int)
  gloom : (Int, Int, Int)
  ||| Whether torches hang on the walls, one every other cell
  torches : Bool
  ||| The parity (x + y) of the party's cell, which anchors the torches
  parity : Int
  ||| Which way the party faces, 0 to 3 from north, which turns the far
  ||| mountains and the clouds
  heading : Int

||| Plain daylight and a black gloom.
export
plainLight : Lighting
plainLight = MkLighting Day (100, 100, 100) (0, 0, 0) False 0 0

||| The light of each dungeon: torches in the labyrinth and the castle, blue
||| in the ice, green in the sewer, red in the volcano.
export
siteLight : Phase -> Maybe Site -> Lighting
siteLight ph Nothing = { phase := ph } plainLight
siteLight _ (Just s) = MkLighting Day (fst (tint s)) (snd (tint s)) (lit s) 0 0
  where
    lit : Site -> Bool
    lit Labyrinth = True
    lit Temple = True
    lit Castle = True
    lit Manor = True
    lit Jail = True
    lit Mine = True
    lit _ = False

    tint : Site -> ((Int, Int, Int), (Int, Int, Int))
    tint Labyrinth = ((116, 100, 80), (0, 0, 0))
    tint Temple = ((110, 104, 88), (24, 16, 8))
    tint Sewer = ((88, 106, 80), (8, 20, 10))
    tint Wreck = ((86, 102, 108), (4, 14, 22))
    tint Tomb = ((94, 92, 112), (16, 8, 24))
    tint IceCave = ((86, 102, 126), (6, 14, 30))
    tint Mine = ((104, 88, 68), (0, 0, 0))
    tint Shrine = ((104, 104, 104), (30, 30, 34))
    tint FrostKeep = ((94, 104, 120), (24, 30, 40))
    tint Castle = ((114, 100, 82), (0, 0, 0))
    tint Volcano = ((120, 86, 68), (40, 6, 0))
    tint Spring = ((86, 108, 112), (4, 22, 26))
    tint Manor = ((114, 106, 78), (0, 0, 0))
    tint Jail = ((84, 84, 84), (0, 0, 0))

||| A colour lit at `dist`: indoors tinted by the glow and fading into the
||| gloom, outdoors dimmed by the time of day and fading into the haze.
litRGB : Lighting -> Bool -> Int -> (Int, Int, Int) -> (Int, Int, Int)
litRGB lt True dist c =
  let (gr, gg, gb) = lt.glow
      (r, g, b) = c
  in mix (lightAlong True dist) ((r * gr) `div` 100, (g * gg) `div` 100, (b * gb) `div` 100) lt.gloom
litRGB lt False dist c = mix (lightAlong False dist) (shade (dayLight lt.phase) c) (haze lt.phase)

||| The ceiling: rough stone crossed by a beam at every cell.
ceilRGB : Spot -> (Int, Int, Int)
ceilRGB s = if not (tooFine 64 s.dv) && s.v < max 6 s.dv then (62, 48, 36) else (40, 42, 58)

||| The colours of the pictures: monsters and things in the view.  An
||| unknown character shows magenta.
paintRGB : Char -> (Int, Int, Int)
paintRGB 'g' = (90, 200, 100)
paintRGB 'G' = (40, 120, 55)
paintRGB 'w' = (240, 240, 240)
paintRGB 'k' = (12, 12, 12)
paintRGB 'b' = (130, 92, 58)
paintRGB 'r' = (180, 86, 64)
paintRGB 'p' = (230, 150, 160)
paintRGB 'y' = (176, 136, 60)
paintRGB 'W' = (226, 220, 198)
paintRGB 'v' = (96, 64, 118)
paintRGB 'V' = (62, 42, 82)
paintRGB 'z' = (122, 142, 100)
paintRGB 'c' = (82, 72, 92)
paintRGB 'o' = (172, 132, 84)
paintRGB 'R' = (196, 44, 36)
paintRGB 'O' = (244, 160, 44)
paintRGB 'B' = (164, 190, 228)
paintRGB 's' = (150, 150, 160)
paintRGB 'K' = (26, 18, 34)
paintRGB _ = (255, 0, 255)

||| A palette colour lit up by a flash of colour `c`; the dark rim stays.
export
flashColor : (Int, Int, Int) -> Char -> Color
flashColor _ 'K' = rgb (paintRGB 'K')
flashColor c p = rgb (mix 80 c (paintRGB p))

||| Where a column of the view falls on the panorama around the party,
||| 192 columns wide, one view (48 columns) to each heading.
panorama : Lighting -> Int -> Int
panorama lt x = (x + 48 * lt.heading) `mod` 192

||| How many rows the far mountains rise above the horizon at panorama
||| column `c`: two ridges of different widths laid over each other.
ridge : Int -> Int
ridge c = 1 + (abs (c `mod` 32 - 16) * 3) `div` 16 + (abs ((c * 3) `mod` 40 - 20)) `div` 8

||| The clouds: a few flat ellipses at fixed places on the panorama.
cloudAt : Int -> Int -> Bool
cloudAt c y = any inside [ (22, 5, 9, 2), (18, 3, 5, 1), (74, 3, 12, 2), (79, 1, 6, 1)
                         , (128, 7, 8, 1), (168, 4, 11, 2), (164, 2, 5, 1) ]
  where
    -- measured against ry + 1 rather than ry, so the ends of a cloud
    -- are blunt rather than a single pixel
    inside : (Int, Int, Int, Int) -> Bool
    inside (cx, cy, rx, ry) =
      let dx = min (abs (c - cx)) (192 - abs (c - cx))
          dy = y - cy
          r = ry + 1
      in abs dy <= ry && dx * dx * r * r + dy * dy * rx * rx <= rx * rx * r * r

cloudRGB : Phase -> (Int, Int, Int)
cloudRGB Dawn = (250, 200, 170)
cloudRGB Day = (240, 244, 250)
cloudRGB Dusk = (236, 150, 130)
cloudRGB Night = (0, 0, 0)

||| The sky with far mountains on the horizon, half lost in the haze, and
||| clouds except at night.
skyPixel : Lighting -> Int -> Int -> (Int, Int, Int)
skyPixel lt x y =
  let c = panorama lt x
  in if y >= horizon - ridge c then mix 55 (shade (dayLight lt.phase) (92, 102, 126)) (haze lt.phase)
     else if lt.phase /= Night && cloudAt c y then cloudRGB lt.phase
     else skyAt lt.phase x y

||| Whether a torch hangs on the side walls of the cell in band `d`: on
||| every other cell, counted from where the party stands, so a torch
||| comes one band nearer with each step forward.
export
torchAt : Lighting -> Nat -> Bool
torchAt lt d = lt.torches && (lt.parity + cast d) `mod` 2 == 0

||| A torch in the middle of a side wall: an iron bracket and a flame.
||| The flame gives its own light (`True`); the bracket is lit like the
||| wall.  Too far away to make out, it is left off.
torchRGB : Spot -> Maybe (Bool, (Int, Int, Int))
torchRGB s =
  if s.du > 12 then Nothing
  else if s.u >= 27 && s.u < 37 && s.v >= 14 && s.v < 22 then Just (True, (255, 236, 140))
  else if s.u >= 22 && s.u < 42 && s.v >= 10 && s.v < 28 then Just (True, (240, 140, 40))
  else if s.u >= 26 && s.u < 38 && s.v >= 28 && s.v < 40 then Just (False, (44, 40, 36))
  else Nothing

||| A window in each plaster panel of a house, between the beams.
windowAt : Spot -> Bool
windowAt s = s.du <= 4 && s.v >= 24 && s.v < 36 && s.u `mod` 16 >= 5 && s.u `mod` 16 < 11

||| Whether the lamps are lit indoors: from dusk till dawn.
lampsLit : Phase -> Bool
lampsLit Dusk = True
lampsLit Night = True
lampsLit _ = False

||| The wall of a house: its windows dark glass by day and lit, as bright
||| far away as near, from dusk till dawn.
houseFace : Lighting -> Bool -> Spot -> Color
houseFace lt facing s =
  if windowAt s
     then if lampsLit lt.phase then rgb (255, 212, 120) else rgb (litRGB lt False s.dist (60, 76, 96))
     else rgb (litRGB lt False s.dist (wallRGB facing Building Face s))

||| The colour of the surface at pixel (x, y) of the view.
export
surfaceColorAt : Lighting -> Int -> Int -> Surface -> Color
surfaceColorAt lt _ _ (Ceil _ s) = rgb (litRGB lt True s.dist (ceilRGB s))
surfaceColorAt lt x y Sky = rgb (skyPixel lt x y)
surfaceColorAt lt _ _ (Floor _ g s) = rgb (litRGB lt (indoorGround g) s.dist (groundRGB g s))
surfaceColorAt lt _ _ (Front _ Building Face s) = houseFace lt True s
surfaceColorAt lt _ _ (Side _ Building Face s) = houseFace lt False s
surfaceColorAt lt _ _ (Front _ k p s) = rgb (litRGB lt (indoor k) s.dist (wallRGB True k p s))
surfaceColorAt lt _ _ (Side d k Face s) =
  case (if torchAt lt d then torchRGB s else Nothing) of
    Just (True, c) => rgb c
    Just (False, c) => rgb (litRGB lt True s.dist c)
    Nothing => rgb (litRGB lt (indoor k) s.dist (wallRGB False k Face s))
surfaceColorAt lt _ _ (Side _ k p s) = rgb (litRGB lt (indoor k) s.dist (wallRGB False k p s))
surfaceColorAt lt _ _ Void = rgb lt.gloom
surfaceColorAt _ _ _ (Paint c) = rgb (paintRGB c)
surfaceColorAt lt _ _ (Prop c inside d) = rgb (litRGB lt inside d (paintRGB c))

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

||| The colour of an xterm index from the cube or the grey ramp.
export
indexRGB : Bits8 -> (Int, Int, Int)
indexRGB n =
  let i = cast {to = Int} n
  in if i >= 232 then (8 + 10 * (i - 232), 8 + 10 * (i - 232), 8 + 10 * (i - 232))
     else (cubeLevel ((i - 16) `div` 36), cubeLevel ((i - 16) `div` 6 `mod` 6), cubeLevel ((i - 16) `mod` 6))

||| A view pixel in 256 colours, dithered so that a faintly tinted colour
||| keeps its hue: the cube cannot show a tint weaker than 40 a channel, so
||| a 4 x 4 pattern mixes the nearest grey with the nearest cube colour of
||| the same hue.  Only these two take part, so no third hue shows up; dark
||| colours and pairs far apart in brightness get the nearest colour alone,
||| as the dots would show.
export
adaptAt : ColorMode -> Int -> Int -> Color -> Color
adaptAt Ansi256 x y (RGB r g b) =
  let (lo, hi, share) = tintPair (cast r, cast g, cast b)
  in Indexed (if bayer < share then hi else lo)
  where
    bayer : Int
    bayer = case (y `mod` 4, x `mod` 4) of
      (0, 0) => 0
      (0, 1) => 8
      (0, 2) => 2
      (0, 3) => 10
      (1, 0) => 12
      (1, 1) => 4
      (1, 2) => 14
      (1, 3) => 6
      (2, 0) => 3
      (2, 1) => 11
      (2, 2) => 1
      (2, 3) => 9
      (3, 0) => 15
      (3, 1) => 7
      (3, 2) => 13
      _ => 5

    weighed : (Int, Int, Int) -> (Int, Int, Int) -> Int
    weighed (r, g, b) (r', g', b') = 3 * sq (r - r') + 4 * sq (g - g') + 2 * sq (b - b')

    lum9 : (Int, Int, Int) -> Int
    lum9 (r, g, b) = 3 * r + 4 * g + 2 * b

    -- the cube levels at or below v and the next one up
    around : Int -> List Int
    around v = let lo = if v < 95 then 0 else min 5 ((v - 55) `div` 40) in nub [lo, min 5 (lo + 1)]

    -- whether k turns one of r-g, g-b, b-r of c the other way round, flattens
    -- a clear one or makes one out of next to nothing
    sameHue : (Int, Int, Int) -> (Int, Int, Int) -> Bool
    sameHue (r, g, b) (r', g', b') = all keeps [(r - g, r' - g'), (g - b, g' - b'), (b - r, b' - r')]
      where
        keeps : (Int, Int) -> Bool
        keeps (dc, dk) =
          if abs dc < 6 then abs dk < 40
          else if dk == 0 then abs dc < 20
          else (dc > 0) == (dk > 0)

    nearestOf : (Int, Int, Int) -> List Bits8 -> Bits8
    nearestOf c (n :: ns) = foldl (\m, k => if weighed c (indexRGB k) < weighed c (indexRGB m) then k else m) n ns
    nearestOf c [] = to256 (fst c) (fst (snd c)) (snd (snd c))

    tintPair : (Int, Int, Int) -> (Bits8, Bits8, Int)
    tintPair c@(r, g, b) =
      let plain = to256 r g b
          avg = (r + g + b) `div` 3
          gl = max 0 (min 23 ((max 0 (avg - 8)) `div` 10))
          greys = map (\i => cast (232 + i)) (nub [gl, min 23 (gl + 1)])
          cubes = [ cast (16 + 36 * i + 6 * j + k) | i <- around r, j <- around g, k <- around b
                  , not (i == j && j == k), sameHue c (cubeLevel i, cubeLevel j, cubeLevel k) ]
      in if lum9 c < 585 || null cubes then (plain, plain, 0) else
         let gr = nearestOf c greys
             cu = nearestOf c cubes
             (gr', gg, gb) = indexRGB gr
             (cr, cg, cb) = indexRGB cu
         in if abs (lum9 (gr', gg, gb) - lum9 (cr, cg, cb)) > 225 then (plain, plain, 0) else
            let (dr, dg, db) = (cr - gr', cg - gg, cb - gb)
                den = 3 * dr * dr + 4 * dg * dg + 2 * db * db
                num = 3 * dr * (r - gr') + 4 * dg * (g - gg) + 2 * db * (b - gb)
            in if den == 0 || num <= 0 then (gr, gr, 0)
               else (gr, cu, min 16 ((32 * num + den) `div` (2 * den)))
adaptAt m _ _ c = adapt m c

||| A style with both colours adapted.
export
adaptStyle : ColorMode -> Style -> Style
adaptStyle m s = { fg $= adapt m, bg $= adapt m } s

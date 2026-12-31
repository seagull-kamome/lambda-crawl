||| The first-person view as a picture of surfaces.
|||
||| The view is `viewW` x `viewH` square pixels.  Band `d` (the `d`-th cell
||| ahead, 0 being the party's own) lies between the nested rectangles
||| `d` and `d + 1`, whose corners are `(boundX d, boundY d)` and the
||| mirror image.  A pixel inside rectangle `d + 1` belongs to a band
||| further away unless band `d` has a front wall; a pixel between the two
||| rectangles shows band `d`'s side walls, ceiling or floor, or through a
||| side opening the far wall of the neighbouring cell.
|||
||| Nothing here knows about colour: `Render.Theme` maps surfaces to
||| colours, and the tests compare an ASCII picture of the surfaces.
module LambdaCrawl.Render.Raster

import Data.List
import LambdaCrawl.Core.Level
import LambdaCrawl.Core.View
import LambdaCrawl.Render.Sprite
import public LambdaCrawl.Render.Size

%default total

public export
viewW : Int
viewW = 48

public export
viewH : Int
viewH = 40

||| How many cells ahead the view shows.
public export
viewDepth : Nat
viewDepth = 4

baseBoundX : Nat -> Int
baseBoundX 0 = 0
baseBoundX 1 = 8
baseBoundX 2 = 14
baseBoundX 3 = 18
baseBoundX _ = 21

baseBoundY : Nat -> Int
baseBoundY 0 = 0
baseBoundY 1 = 7
baseBoundY 2 = 12
baseBoundY 3 = 15
baseBoundY _ = 17

||| Which part of a wall a pixel is on.  `Rim` outlines the wall.
public export
data Part = Face | Rim | DoorPanel | LockPanel | SealPanel

public export
Eq Part where
  Face == Face = True
  Rim == Rim = True
  DoorPanel == DoorPanel = True
  LockPanel == LockPanel = True
  SealPanel == SealPanel = True
  _ == _ = False

||| Where on its surface a pixel lies: `u` across and `v` down (or, on
||| floors and ceilings, along the line of sight), both 0 to 63 over one
||| cell; how far away it is, in sixteenths of a cell; and how much of `u`
||| and `v` one pixel spans, so a pattern can draw its lines one pixel
||| wide and leave out what is too fine to show.
public export
record Spot where
  constructor MkSpot
  u : Int
  v : Int
  dist : Int
  du : Int
  dv : Int

||| A surface and the band it belongs to (0 = nearest).  Walls carry the
||| barrier they are made of, floors their ground.
public export
data Surface
  = Ceil Nat Spot
  | Sky
  | Floor Nat Ground Spot
  | Front Nat Barrier Part Spot  -- a wall facing the party
  | Side Nat Barrier Part Spot   -- a wall along the line of sight
  | Void            -- beyond the last band
  | Paint Char      -- a monster picture; the palette is in `Render.Theme`
  | Prop Char Bool Int  -- a thing standing in the view: palette, indoors, distance

isDoor : Edge -> Bool
isDoor Door = True
isDoor Locked = True
isDoor Sealed = True
isDoor (Barred _) = True
isDoor Gate = True
isDoor CogDoor = True
isDoor RiddleDoor = True
isDoor _ = False

||| The panel of a door: wood, iron for a locked one, and the seal.
panel : Edge -> Part
panel Locked = LockPanel
panel Sealed = SealPanel
panel (Barred _) = LockPanel
panel Gate = LockPanel
panel CogDoor = LockPanel
panel RiddleDoor = SealPanel
panel _ = DoorPanel

export
horizon : Int
horizon = viewH `div` 2

||| `n` in 0 to 63, wrapping.
wrap64 : Int -> Int
wrap64 n = let m = n `mod` 64 in if m < 0 then m + 64 else m

||| `n` in 0 to 63, clamped.
clamp64 : Int -> Int
clamp64 n = if n < 0 then 0 else if n > 63 then 63 else n

||| Where `p` falls in `lo .. hi`, as 0 to 63.
across : Int -> Int -> Int -> Int
across lo hi p = clamp64 (((p - lo) * 64) `div` (hi - lo + 1))

||| How much of 0 to 63 one pixel spans over `n` pixels.
perPixel : Int -> Int
perPixel n = if n <= 1 then 64 else max 1 (64 `div` n)

||| The spot of a pixel on a wall facing the party, filling `l..r` x `t..b`
||| at the far edge of band `d`.
frontSpot : Nat -> (l, t, r, b : Int) -> Int -> Int -> Spot
frontSpot d l t r b x y = MkSpot (across l r x) (across t b y) (16 * cast d + 16) (perPixel (r - l + 1)) (perPixel (b - t + 1))

||| A pixel of a wall that faces the party and fills `l..r` x `t..b`.
facingPart : Edge -> (l, t, r, b : Int) -> Int -> Int -> Part
facingPart e l t r b x y =
  let w = r - l
      h = b - t
  in if x == l || x == r || y == t || y == b
        then Rim
        else if isDoor e && x >= l + w `div` 4 && x <= r - w `div` 4
                && y >= t + h `div` 4
          then panel e
          else Face

natsBelow : Nat -> List Nat
natsBelow Z = []
natsBelow (S k) = natsBelow k ++ [k]

||| `[0 .. n - 1]`.
export
upTo : Int -> List Int
upTo n = map cast (natsBelow (cast n))

||| Each element with its index.
export
indexed : List a -> List (Int, a)
indexed = go 0
  where
    go : Int -> List a -> List (Int, a)
    go _ [] = []
    go i (x :: xs) = (i, x) :: go (i + 1) xs

||| A picture standing in the view `dist` sixteenths of a cell away,
||| indoors or out, lit like the walls around it.
public export
record Standing where
  constructor MkStanding
  placed : Placed
  dist : Int
  inside : Bool

||| How far away a surface is; the sky and the dark beyond are farthest.
distOf : Surface -> Int
distOf (Ceil _ s) = s.dist
distOf (Floor _ _ s) = s.dist
distOf (Front _ _ _ s) = s.dist
distOf (Side _ _ _ s) = s.dist
distOf (Prop _ _ d) = d
distOf (Paint _) = 0
distOf _ = 100000

||| Pair each row with the one below it: a terminal cell shows two pixels,
||| the upper as the foreground of '▀' and the lower as its background.
export
pairRows : List (List a) -> List (List (a, a))
pairRows (t :: b :: rest) = zip t b :: pairRows rest
pairRows _ = []

||| The letter of a wall face, facing the party or along the sides.
wallChar : Bool -> Barrier -> Char
wallChar f StoneWall = if f then '#' else '='
wallChar f SandstoneWall = if f then 'S' else 's'
wallChar f Hedge = if f then 'H' else 'h'
wallChar f Trees = if f then 'T' else 't'
wallChar f DeepWater = if f then 'W' else 'w'
wallChar f Dune = if f then 'A' else 'a'
wallChar f Mountain = if f then 'M' else 'm'
wallChar f Building = if f then 'B' else 'b'
wallChar f Pines = if f then 'P' else 'p'
wallChar f Reeds = if f then 'R' else 'r'

||| One character per surface, for tests and debugging.  The rock dungeon
||| keeps its old characters; other terrain gets a letter of its own,
||| upper case facing the party and lower case along the sides.
export
surfaceChar : Surface -> Char
surfaceChar (Ceil _ _) = ' '
surfaceChar Sky = '\''
surfaceChar (Floor _ g _) = groundChar g
  where
    groundChar : Ground -> Char
    groundChar StoneFloor = '.'
    groundChar SandstoneFloor = '_'
    groundChar Meadow = '"'
    groundChar ForestPath = ';'
    groundChar Boardwalk = 'b'
    groundChar Sand = ':'
    groundChar Cobble = 'c'
    groundChar Road = '#'
    groundChar Snow = 'w'
    groundChar Marsh = 'm'
surfaceChar (Front _ k Face _) = wallChar True k
surfaceChar (Side _ k Face _) = wallChar False k
surfaceChar (Front _ _ Rim _) = '+'
surfaceChar (Side _ _ Rim _) = '+'
surfaceChar (Front _ _ DoorPanel _) = 'D'
surfaceChar (Side _ _ DoorPanel _) = 'D'
surfaceChar (Front _ _ LockPanel _) = 'L'
surfaceChar (Side _ _ LockPanel _) = 'L'
surfaceChar (Front _ _ SealPanel _) = 'S'
surfaceChar (Side _ _ SealPanel _) = 'S'
surfaceChar Void = ' '
surfaceChar (Paint c) = c
surfaceChar (Prop c _ _) = c

-- Everything below draws at the size `sz`: the base geometry scaled.
parameters (sz : ViewSize)
  boundX : Nat -> Int
  boundX d = scaleX sz (baseBoundX d)

  boundY : Nat -> Int
  boundY d = scaleY sz (baseBoundY d)

  ||| The row of the horizon at this size.
  hor : Int
  hor = sz.h `div` 2

  ||| The far edge of band `d` on the screen; beyond the last band the
  ||| ground runs on to the hor.
  nextY : Nat -> Int
  nextY d = if boundY (S d) > boundY d then boundY (S d) else hor

  ||| The spot of a floor or ceiling pixel at (x, y) in band `d`: how far it
  ||| lies from the row, and where across the cells it falls.
  groundSpot : Nat -> Int -> Int -> Spot
  groundSpot d x y =
    let yy = if y < hor then y else sz.h - 1 - y
        y0 = boundY d
        span = nextY d - y0
        f = if span <= 0 then 0 else ((yy - y0) * 16) `div` span
        x0 = boundX d
        xl = x0 + ((boundX (S d) - x0) * f) `div` 16
        w = sz.w - 2 * xl
        dist = 16 * cast d + f
    in MkSpot (wrap64 (((x - xl) * 64) `div` (if w <= 0 then 1 else w))) (wrap64 (dist * 4)) dist
              (perPixel w) (perPixel span)

  ||| What is overhead in band `d`: the ceiling, or the sky outdoors.
  overhead : Band -> Nat -> Int -> Int -> Surface
  overhead b d x y = if b.outdoor then Sky else Ceil d (groundSpot d x y)

  ceilOrFloor : Band -> Nat -> Int -> Int -> Surface
  ceilOrFloor b d x y = if y < hor then overhead b d x y else Floor d b.ground (groundSpot d x y)

  ||| A low barrier, such as deep water, shows only below the hor.
  wallOr : Band -> Nat -> Barrier -> Int -> Int -> Surface -> Surface
  wallOr b d k x y s = if low k && y < hor then overhead b d x y else s

  ||| A pixel left of rectangle `d + 1`, at column `mx` (the right half is
  ||| mirrored onto the left before it gets here).
  sidePixel : Band -> Nat -> (side, farOfNeighbour : Edge) -> (sideWall, farWall : Barrier)
              -> (x, mx, y : Int) -> Surface
  sidePixel b d side far sk fk x mx y =
    let x0 = boundX d
        x1 = boundX (S d)
        y0 = boundY d
        y1 = boundY (S d)
    in case side of
         Open =>
           if far /= Open && y >= y1 && y <= sz.h - 1 - y1
              then let l = x1 - (sz.w - 2 * x1)
                       r = x1 - 1
                       spot = frontSpot d l y1 r (sz.h - 1 - y1) mx y
                       spot' = if x == mx then spot else { u $= (63 -) } spot
                   in wallOr b d fk x y (Front d fk (facingPart far l y1 r (sz.h - 1 - y1) mx y) spot')
              else ceilOrFloor b d x y
         _ =>
           let top = y0 + ((mx - x0) * (y1 - y0)) `div` (x1 - x0)
               bot = sz.h - 1 - top
               bw = x1 - x0
               spot = MkSpot (across x0 (x1 - 1) mx) (across top bot y) (16 * cast d + ((mx - x0) * 16) `div` bw)
                             (perPixel bw) (perPixel (bot - top + 1))
           in if y < top || y > bot
                 then ceilOrFloor b d x y
                 else wallOr b d sk x y $
                   if y == top || y == bot || mx == x0 || mx == x1 - 1
                   then Side d sk Rim spot
                   else if isDoor side && mx >= x0 + bw `div` 4
                           && mx <= x1 - 1 - bw `div` 4
                           && y >= top + (bot - top) `div` 4
                     then Side d sk (panel side) spot
                     else Side d sk Face spot

  ||| The surface at pixel (x, y).
  export
  surfaceAt : List Band -> Int -> Int -> Surface
  surfaceAt bands x y = go 0 Nothing bands
    where
      ||| Beyond the last band: darkness indoors, the hor outdoors.
      go : Nat -> Maybe Band -> List Band -> Surface
      go d (Just b) [] = if b.outdoor then ceilOrFloor b d x y else Void
      go _ Nothing [] = Void
      go d _ (b :: rest) =
        let x1 = boundX (S d)
            y1 = boundY (S d)
            r1 = sz.w - 1 - x1
            b1 = sz.h - 1 - y1
        in if x >= x1 && x <= r1 && y >= y1 && y <= b1
              then case b.front of
                     Open => go (S d) (Just b) rest
                     e => wallOr b d b.frontWall x y (Front d b.frontWall (facingPart e x1 y1 r1 b1 x y) (frontSpot d x1 y1 r1 b1 x y))
              else if x < x1
                then sidePixel b d b.left b.leftFront b.leftWall b.leftFrontWall x x y
                else if x > r1
                  then sidePixel b d b.right b.rightFront b.rightWall b.rightFrontWall x (sz.w - 1 - x) y
                  else ceilOrFloor b d x y

  ||| A thing on the floor of the cell in band `d`, in the middle of it,
  ||| `pct` percent of the cell wide.
  export
  standingAt : Bool -> Int -> Nat -> List (List Char) -> Standing
  standingAt inside pct d rows =
    let xm = (boundX d + boundX (S d)) `div` 2
        ym = (boundY d + boundY (S d)) `div` 2
        side = ((sz.w - 2 * xm) * pct) `div` 100
        floorRow = sz.h - 1 - ym
    in MkStanding (MkPlaced rows (sz.w `div` 2 - side `div` 2) (floorRow - (side * 15) `div` 16) side)
                  (16 * cast d + 8) inside

  ||| A tree in the cell beside the one in band `d`, on the left or right.
  export
  besideAt : Bool -> Nat -> List (List Char) -> Standing
  besideAt left d rows =
    let xm = (boundX d + boundX (S d)) `div` 2
        ym = (boundY d + boundY (S d)) `div` 2
        w = sz.w - 2 * xm
        side = (w * 9) `div` 10
        -- nearer the road than the middle of the cell beside, so the trunk of
        -- the nearest tree stays on the screen
        reach = (w * 7) `div` 10
        cx = if left then sz.w `div` 2 - reach else sz.w `div` 2 + reach
        floorRow = sz.h - 1 - ym
    in MkStanding (MkPlaced rows (cx - side `div` 2) (floorRow - (side * 14) `div` 16) side) (16 * cast d + 8) False

  ||| All pixels, top row first.  Monster pictures cover everything, the
  ||| first covering a pixel winning; a standing thing (nearest first) only
  ||| shows where it is nearer than the surface behind it.
  export
  pixelRowsScene : List Band -> List Standing -> List Placed -> List (List Surface)
  pixelRowsScene bands props pics =
    map (\y => map (\x => pixel x y) (upTo sz.w)) (upTo sz.h)
    where
      paintAt : List Placed -> Int -> Int -> Maybe Char
      paintAt [] _ _ = Nothing
      paintAt (p :: ps) x y = case placedAt p x y of
                                Just c => Just c
                                Nothing => paintAt ps x y

      propAt : List Standing -> Int -> Int -> Surface -> Surface
      propAt [] _ _ s = s
      propAt (p :: ps) x y s = case placedAt p.placed x y of
                                 Just c => if p.dist < distOf s then Prop c p.inside p.dist else propAt ps x y s
                                 Nothing => propAt ps x y s

      pixel : Int -> Int -> Surface
      pixel x y = case paintAt pics x y of
                    Just c => Paint c
                    Nothing => propAt props x y (surfaceAt bands x y)

  ||| All pixels with monster pictures over the walls.
  export
  pixelRowsPlaced : List Band -> List Placed -> List (List Surface)
  pixelRowsPlaced bands pics = pixelRowsScene bands [] pics

  ||| All pixels with at most one picture, in the middle.
  export
  pixelRowsWith : List Band -> Maybe (List (List Char)) -> List (List Surface)
  pixelRowsWith bands pic = pixelRowsPlaced bands (maybe [] (\p => battleLayoutIn sz [p]) pic)

  export
  pixelRows : List Band -> List (List Surface)
  pixelRows bands = pixelRowsWith bands Nothing

  export
  asciiViewWith : List Band -> Maybe (List (List Char)) -> List String
  asciiViewWith bands pic = map (pack . map surfaceChar) (pixelRowsWith bands pic)

  export
  asciiView : List Band -> List String
  asciiView bands = asciiViewWith bands Nothing

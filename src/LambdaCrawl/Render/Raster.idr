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

boundX : Nat -> Int
boundX 0 = 0
boundX 1 = 8
boundX 2 = 14
boundX 3 = 18
boundX _ = 21

boundY : Nat -> Int
boundY 0 = 0
boundY 1 = 7
boundY 2 = 12
boundY 3 = 15
boundY _ = 17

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

||| A surface and the band it belongs to (0 = nearest).  Walls carry the
||| barrier they are made of, floors their ground.
public export
data Surface
  = Ceil Nat
  | Sky
  | Floor Nat Ground
  | Front Nat Barrier Part  -- a wall facing the party
  | Side Nat Barrier Part   -- a wall along the line of sight
  | Void            -- beyond the last band
  | Paint Char      -- a monster picture; the palette is in `Render.Theme`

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

horizon : Int
horizon = viewH `div` 2

||| What is overhead in band `d`: the ceiling, or the sky outdoors.
overhead : Band -> Nat -> Surface
overhead b d = if b.outdoor then Sky else Ceil d

ceilOrFloor : Band -> Nat -> Int -> Surface
ceilOrFloor b d y = if y < horizon then overhead b d else Floor d b.ground

||| A low barrier, such as deep water, shows only below the horizon.
wallOr : Band -> Nat -> Barrier -> Int -> Surface -> Surface
wallOr b d k y s = if low k && y < horizon then overhead b d else s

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

||| A pixel left of rectangle `d + 1`, at column `mx` (the right half is
||| mirrored onto the left before it gets here).
sidePixel : Band -> Nat -> (side, farOfNeighbour : Edge) -> (sideWall, farWall : Barrier)
            -> (mx, y : Int) -> Surface
sidePixel b d side far sk fk mx y =
  let x0 = boundX d
      x1 = boundX (S d)
      y0 = boundY d
      y1 = boundY (S d)
  in case side of
       Open =>
         if far /= Open && y >= y1 && y <= viewH - 1 - y1
            then wallOr b d fk y (Front d fk (facingPart far (x1 - (viewW - 2 * x1)) y1 (x1 - 1) (viewH - 1 - y1) mx y))
            else ceilOrFloor b d y
       _ =>
         let top = y0 + ((mx - x0) * (y1 - y0)) `div` (x1 - x0)
             bot = viewH - 1 - top
             bw = x1 - x0
         in if y < top || y > bot
               then ceilOrFloor b d y
               else wallOr b d sk y $
                 if y == top || y == bot || mx == x0 || mx == x1 - 1
                 then Side d sk Rim
                 else if isDoor side && mx >= x0 + bw `div` 4
                         && mx <= x1 - 1 - bw `div` 4
                         && y >= top + (bot - top) `div` 4
                   then Side d sk (panel side)
                   else Side d sk Face

||| The surface at pixel (x, y).
export
surfaceAt : List Band -> Int -> Int -> Surface
surfaceAt bands x y = go 0 Nothing bands
  where
    ||| Beyond the last band: darkness indoors, the horizon outdoors.
    go : Nat -> Maybe Band -> List Band -> Surface
    go d (Just b) [] = if b.outdoor then ceilOrFloor b d y else Void
    go _ Nothing [] = Void
    go d _ (b :: rest) =
      let x1 = boundX (S d)
          y1 = boundY (S d)
          r1 = viewW - 1 - x1
          b1 = viewH - 1 - y1
      in if x >= x1 && x <= r1 && y >= y1 && y <= b1
            then case b.front of
                   Open => go (S d) (Just b) rest
                   e => wallOr b d b.frontWall y (Front d b.frontWall (facingPart e x1 y1 r1 b1 x y))
            else if x < x1
              then sidePixel b d b.left b.leftFront b.leftWall b.leftFrontWall x y
              else if x > r1
                then sidePixel b d b.right b.rightFront b.rightWall b.rightFrontWall (viewW - 1 - x) y
                else ceilOrFloor b d y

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

||| All pixels, top row first, with monster pictures over the walls; the
||| first picture covering a pixel wins.
export
pixelRowsPlaced : List Band -> List Placed -> List (List Surface)
pixelRowsPlaced bands pics =
  map (\y => map (\x => pixel x y) (upTo viewW)) (upTo viewH)
  where
    paintAt : List Placed -> Int -> Int -> Maybe Char
    paintAt [] _ _ = Nothing
    paintAt (p :: ps) x y = case placedAt p x y of
                              Just c => Just c
                              Nothing => paintAt ps x y

    pixel : Int -> Int -> Surface
    pixel x y = case paintAt pics x y of
                  Just c => Paint c
                  Nothing => surfaceAt bands x y

||| All pixels with at most one picture, in the middle.
export
pixelRowsWith : List Band -> Maybe (List (List Char)) -> List (List Surface)
pixelRowsWith bands pic = pixelRowsPlaced bands (maybe [] (\p => battleLayout [p]) pic)

export
pixelRows : List Band -> List (List Surface)
pixelRows bands = pixelRowsWith bands Nothing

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
surfaceChar (Ceil _) = ' '
surfaceChar Sky = '\''
surfaceChar (Floor _ g) = groundChar g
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
surfaceChar (Front _ k Face) = wallChar True k
surfaceChar (Side _ k Face) = wallChar False k
surfaceChar (Front _ _ Rim) = '+'
surfaceChar (Side _ _ Rim) = '+'
surfaceChar (Front _ _ DoorPanel) = 'D'
surfaceChar (Side _ _ DoorPanel) = 'D'
surfaceChar (Front _ _ LockPanel) = 'L'
surfaceChar (Side _ _ LockPanel) = 'L'
surfaceChar (Front _ _ SealPanel) = 'S'
surfaceChar (Side _ _ SealPanel) = 'S'
surfaceChar Void = ' '
surfaceChar (Paint c) = c

export
asciiViewWith : List Band -> Maybe (List (List Char)) -> List String
asciiViewWith bands pic = map (pack . map surfaceChar) (pixelRowsWith bands pic)

export
asciiView : List Band -> List String
asciiView bands = asciiViewWith bands Nothing

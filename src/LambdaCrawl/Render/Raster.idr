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
data Part = Face | Rim | DoorPanel | LockPanel

public export
Eq Part where
  Face == Face = True
  Rim == Rim = True
  DoorPanel == DoorPanel = True
  LockPanel == LockPanel = True
  _ == _ = False

||| A surface and the band it belongs to (0 = nearest).
public export
data Surface
  = Ceil Nat
  | Floor Nat
  | Front Nat Part  -- a wall facing the party
  | Side Nat Part   -- a wall along the line of sight
  | Void            -- beyond the last band
  | Paint Char      -- a monster picture; the palette is in `Render.Theme`

isDoor : Edge -> Bool
isDoor Door = True
isDoor Locked = True
isDoor _ = False

||| The panel of a door: wood, or iron for a locked one.
panel : Edge -> Part
panel Locked = LockPanel
panel _ = DoorPanel

ceilOrFloor : Nat -> Int -> Surface
ceilOrFloor d y = if y < viewH `div` 2 then Ceil d else Floor d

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
sidePixel : Nat -> (side, farOfNeighbour : Edge) -> (mx, y : Int) -> Surface
sidePixel d side far mx y =
  let x0 = boundX d
      x1 = boundX (S d)
      y0 = boundY d
      y1 = boundY (S d)
  in case side of
       Open =>
         if far /= Open && y >= y1 && y <= viewH - 1 - y1
            then Front d (facingPart far (x1 - (viewW - 2 * x1)) y1 (x1 - 1) (viewH - 1 - y1) mx y)
            else ceilOrFloor d y
       _ =>
         let top = y0 + ((mx - x0) * (y1 - y0)) `div` (x1 - x0)
             bot = viewH - 1 - top
             bw = x1 - x0
         in if y < top || y > bot
               then ceilOrFloor d y
               else if y == top || y == bot || mx == x0 || mx == x1 - 1
                 then Side d Rim
                 else if isDoor side && mx >= x0 + bw `div` 4
                         && mx <= x1 - 1 - bw `div` 4
                         && y >= top + (bot - top) `div` 4
                   then Side d (panel side)
                   else Side d Face

||| The surface at pixel (x, y).
export
surfaceAt : List Band -> Int -> Int -> Surface
surfaceAt bands x y = go 0 bands
  where
    go : Nat -> List Band -> Surface
    go _ [] = Void
    go d (b :: rest) =
      let x1 = boundX (S d)
          y1 = boundY (S d)
          r1 = viewW - 1 - x1
          b1 = viewH - 1 - y1
      in if x >= x1 && x <= r1 && y >= y1 && y <= b1
            then case b.front of
                   Open => go (S d) rest
                   e => Front d (facingPart e x1 y1 r1 b1 x y)
            else if x < x1
              then sidePixel d b.left b.leftFront x y
              else if x > r1
                then sidePixel d b.right b.rightFront (viewW - 1 - x) y
                else ceilOrFloor d y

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

||| All pixels, top row first, with a monster picture over the walls.
export
pixelRowsWith : List Band -> Maybe (List (List Char)) -> List (List Surface)
pixelRowsWith bands pic =
  map (\y => map (\x => pixel x y) (upTo viewW)) (upTo viewH)
  where
    pixel : Int -> Int -> Surface
    pixel x y = case pic >>= \p => spriteAt p x y of
                  Just c => Paint c
                  Nothing => surfaceAt bands x y

export
pixelRows : List Band -> List (List Surface)
pixelRows bands = pixelRowsWith bands Nothing

||| Pair each row with the one below it: a terminal cell shows two pixels,
||| the upper as the foreground of '▀' and the lower as its background.
export
pairRows : List (List a) -> List (List (a, a))
pairRows (t :: b :: rest) = zip t b :: pairRows rest
pairRows _ = []

||| One character per surface, for tests and debugging.
export
surfaceChar : Surface -> Char
surfaceChar (Ceil _) = ' '
surfaceChar (Floor _) = '.'
surfaceChar (Front _ Face) = '#'
surfaceChar (Side _ Face) = '='
surfaceChar (Front _ Rim) = '+'
surfaceChar (Side _ Rim) = '+'
surfaceChar (Front _ DoorPanel) = 'D'
surfaceChar (Side _ DoorPanel) = 'D'
surfaceChar (Front _ LockPanel) = 'L'
surfaceChar (Side _ LockPanel) = 'L'
surfaceChar Void = ' '
surfaceChar (Paint c) = c

export
asciiViewWith : List Band -> Maybe (List (List Char)) -> List String
asciiViewWith bands pic = map (pack . map surfaceChar) (pixelRowsWith bands pic)

export
asciiView : List Band -> List String
asciiView bands = asciiViewWith bands Nothing

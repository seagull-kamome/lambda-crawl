||| A dungeon floor as a grid of cells with a wall, door or opening on
||| every edge.
|||
||| Levels are written as text with one character per cell and one per
||| edge.  For a level `w` cells wide and `h` cells high there are
||| `2h + 1` rows of `2w + 1` characters.  Cell (x, y) is the character at
||| column `2x + 1` of row `2y + 1`; its four edges are the characters next
||| to it, and the characters at even columns of even rows are corners.
|||
|||     +-+-+
|||     |.D.|      '|' and '-' are walls, 'D' a door, ' ' an opening.
|||     + +-+
|||     |. .|
|||     +-+-+
|||
||| Neighbouring cells share the character of their common edge, so the
||| two sides of a wall can never disagree.
module LambdaCrawl.Core.Level

import Data.List
import LambdaCrawl.Core.Geometry

%default total

public export
data Edge = Open | Wall | Door

public export
Eq Edge where
  Open == Open = True
  Wall == Wall = True
  Door == Door = True
  _ == _ = False

public export
Show Edge where
  show Open = "Open"
  show Wall = "Wall"
  show Door = "Door"

public export
record Level where
  constructor MkLevel
  name : String
  width : Nat
  height : Nat
  grid : List (List Char)

nth : Nat -> List a -> Maybe a
nth _ [] = Nothing
nth Z (x :: _) = Just x
nth (S k) (_ :: xs) = nth k xs

half : Nat -> Nat
half (S (S k)) = S (half k)
half _ = Z

isOdd : Nat -> Bool
isOdd Z = False
isOdd (S Z) = True
isOdd (S (S k)) = isOdd k

charAt : Level -> Int -> Int -> Maybe Char
charAt lv gx gy =
  if gx < 0 || gy < 0
     then Nothing
     else nth (cast gy) lv.grid >>= nth (cast gx)

export
inside : Level -> Pos -> Bool
inside lv p =
  p.x >= 0 && p.y >= 0 && p.x < cast lv.width && p.y < cast lv.height

edgeOf : Char -> Edge
edgeOf ' ' = Open
edgeOf 'D' = Door
edgeOf _ = Wall

||| The edge of cell `p` on side `d`.  Everything outside the level is
||| solid rock, so an edge of a cell outside it is a wall.
export
edgeAt : Level -> Pos -> Dir -> Edge
edgeAt lv p d =
  if not (inside lv p)
     then Wall
     else let (dx, dy) = vec d
          in maybe Wall edgeOf (charAt lv (2 * p.x + 1 + dx) (2 * p.y + 1 + dy))

||| Read a level from its text rows; see the module comment for the format.
export
parseLevel : String -> List String -> Either String Level
parseLevel name [] = Left (name ++ ": no rows")
parseLevel name rows@(first :: _) =
  let cols = length first
      lens = map length rows
  in if any (/= cols) lens
        then Left (name ++ ": rows differ in length")
        else if cols < 3 || not (isOdd cols) || length rows < 3 || not (isOdd (length rows))
          then Left (name ++ ": needs an odd number (at least 3) of rows and columns")
          else Right (MkLevel name (half cols) (half (length rows)) (map unpack rows))

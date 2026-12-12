||| Grid positions and the four directions a party can face.
|||
||| `x` grows to the east and `y` to the south, so north is `y - 1`.
module LambdaCrawl.Core.Geometry

%default total

public export
data Dir = North | East | South | West

public export
Eq Dir where
  North == North = True
  East == East = True
  South == South = True
  West == West = True
  _ == _ = False

public export
Show Dir where
  show North = "North"
  show East = "East"
  show South = "South"
  show West = "West"

public export
turnLeft : Dir -> Dir
turnLeft North = West
turnLeft West = South
turnLeft South = East
turnLeft East = North

public export
turnRight : Dir -> Dir
turnRight North = East
turnRight East = South
turnRight South = West
turnRight West = North

public export
opposite : Dir -> Dir
opposite = turnLeft . turnLeft

||| One step in the direction, as (dx, dy).
public export
vec : Dir -> (Int, Int)
vec North = (0, -1)
vec East = (1, 0)
vec South = (0, 1)
vec West = (-1, 0)

public export
record Pos where
  constructor MkPos
  x : Int
  y : Int

public export
Eq Pos where
  a == b = a.x == b.x && a.y == b.y

public export
Show Pos where
  show p = "(" ++ show p.x ++ "," ++ show p.y ++ ")"

public export
offset : Dir -> Pos -> Pos
offset d (MkPos x y) = let (dx, dy) = vec d in MkPos (x + dx) (y + dy)

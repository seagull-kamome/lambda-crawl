||| The automap: the cells the party has visited around its position, with
||| their walls and doors.
|||
||| A window of `2 * radiusX + 1` by `2 * radiusY + 1` cells is drawn with four columns
||| and two rows per cell, so cell (i, j) of the window has its centre at
||| column `4i + 2`, row `2j + 1`, and its corners at even rows and columns
||| that are multiples of four.
module LambdaCrawl.Render.Automap

import Data.List
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level
import LambdaCrawl.Render.Raster

%default total

public export
data MapRole = MapWall | MapDoor | MapFloor | MapPlayer

||| How many cells the window reaches east and west, and north and south,
||| of the party.
public export
radiusX, radiusY : Int
radiusX = 3
radiusY = 2

public export
mapCols : Int
mapCols = 4 * (2 * radiusX + 1) + 1

public export
mapRows : Int
mapRows = 2 * (2 * radiusY + 1) + 1

public export
MapCell : Type
MapCell = (Int, Int, Char, MapRole)

arrow : Dir -> Char
arrow North = '^'
arrow East = '>'
arrow South = 'v'
arrow West = '<'

horizontal : Int -> Int -> Edge -> List MapCell
horizontal cx y Open = []
horizontal cx y Wall = [(cx - 1, y, '-', MapWall), (cx, y, '-', MapWall), (cx + 1, y, '-', MapWall)]
horizontal cx y Door = [(cx - 1, y, '-', MapWall), (cx, y, 'D', MapDoor), (cx + 1, y, '-', MapWall)]

vertical : Int -> Int -> Edge -> List MapCell
vertical x cy Open = []
vertical x cy Wall = [(x, cy, '|', MapWall)]
vertical x cy Door = [(x, cy, 'D', MapDoor)]

||| The characters of one visited cell at window position (i, j).
cellAt : Game -> Pos -> Int -> Int -> List MapCell
cellAt g p i j =
  let cx = 4 * i + 2
      cy = 2 * j + 1
      e = edgeAt g.level p
      centre = if p == g.pos
                  then (cx, cy, arrow g.facing, MapPlayer)
                  else (cx, cy, '.', MapFloor)
      corners = [ (cx + dx, cy + dy, '+', MapWall) | dx <- [-2, 2], dy <- [-1, 1] ]
  in centre :: corners
     ++ horizontal cx (cy - 1) (e North) ++ horizontal cx (cy + 1) (e South)
     ++ vertical (cx - 2) cy (e West) ++ vertical (cx + 2) cy (e East)

export
automap : Game -> List MapCell
automap g =
  concatMap cell [ (i, j) | j <- upTo (2 * radiusY + 1), i <- upTo (2 * radiusX + 1) ]
  where
    cell : (Int, Int) -> List MapCell
    cell (i, j) =
      let p = MkPos (g.pos.x + i - radiusX) (g.pos.y + j - radiusY)
      in if elem p g.visited then cellAt g p i j else []

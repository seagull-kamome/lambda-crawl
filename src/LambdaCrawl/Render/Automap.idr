||| The automap: the cells the party has visited around its position, with
||| their walls and doors.
|||
||| A window of `2 * radiusX + 1` by `2 * radiusY + 1` cells is drawn with four columns
||| and two rows per cell, so cell (i, j) of the window has its centre at
||| column `4i + 2`, row `2j + 1`, and its corners at even rows and columns
||| that are multiples of four.
module LambdaCrawl.Render.Automap

import Data.List
import Data.Maybe
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level
import LambdaCrawl.Render.Raster

%default total

public export
data MapRole = MapWall | MapDoor | MapLock | MapFloor | MapFeature | MapTrap | MapPlayer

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
horizontal cx y Locked = [(cx - 1, y, '-', MapWall), (cx, y, 'L', MapLock), (cx + 1, y, '-', MapWall)]

vertical : Int -> Int -> Edge -> List MapCell
vertical x cy Open = []
vertical x cy Wall = [(x, cy, '|', MapWall)]
vertical x cy Door = [(x, cy, 'D', MapDoor)]
vertical x cy Locked = [(x, cy, 'L', MapLock)]

||| What the inside of a visited cell shows; a trap only once it is known.
||| Stairs take two columns, so they never look like the one-column arrow
||| of the party; the arrow goes on top of their right half.
feature : Feature -> (knownTrap : Bool) -> Int -> Int -> List MapCell
feature UpStairs _ cx cy = [(cx - 1, cy, '<', MapFeature), (cx, cy, '<', MapFeature)]
feature DownStairs _ cx cy = [(cx - 1, cy, '>', MapFeature), (cx, cy, '>', MapFeature)]
feature Chest _ cx cy = [(cx, cy, '$', MapFeature)]
feature Trap True cx cy = [(cx, cy, '^', MapTrap)]
feature _ _ cx cy = [(cx, cy, '.', MapFloor)]

||| Outdoors a blocked edge shows what blocks it.
barrierGlyph : Barrier -> Char
barrierGlyph Trees = 'T'
barrierGlyph DeepWater = '~'
barrierGlyph Mountain = 'M'
barrierGlyph Dune = 'A'
barrierGlyph Hedge = 'h'
barrierGlyph StoneWall = '#'
barrierGlyph SandstoneWall = '#'

groundGlyph : Ground -> Char
groundGlyph Meadow = '"'
groundGlyph ForestPath = ','
groundGlyph Boardwalk = '='
groundGlyph Sand = ':'
groundGlyph _ = '.'

||| One visited cell of the world map: its ground, the town or an
||| entrance, and what blocks each side.
outdoorCell : Game -> Pos -> Int -> Int -> List MapCell
outdoorCell g p i j =
  let cx = 4 * i + 2
      cy = 2 * j + 1
      lv = currentLevel g
      inner = if (g.floor, p) == g.dungeon.town then [(cx, cy, 'H', MapFeature)]
              else if isJust (linkFrom g.dungeon g.floor p) then [(cx, cy, '*', MapFeature)]
              else [(cx, cy, groundGlyph (groundAt lv p), MapFloor)]
      centre = if p == g.pos then inner ++ [(cx, cy, arrow g.facing, MapPlayer)] else inner
      side : Dir -> List (Int, Int)
      side North = [(cx - 1, cy - 1), (cx, cy - 1), (cx + 1, cy - 1)]
      side South = [(cx - 1, cy + 1), (cx, cy + 1), (cx + 1, cy + 1)]
      side West = [(cx - 2, cy)]
      side East = [(cx + 2, cy)]
      blocked : Dir -> List MapCell
      blocked d = if edgeAt lv p d == Open then []
                  else map (\(x, y) => (x, y, barrierGlyph (barrierAt lv p d), MapWall)) (side d)
  in centre ++ concatMap blocked [North, East, South, West]

indoorCell : Game -> Pos -> Int -> Int -> List MapCell
indoorCell g p i j =
  let cx = 4 * i + 2
      cy = 2 * j + 1
      lv = currentLevel g
      e = edgeAt lv p
      inner = feature (featureAt lv p) (elem (g.floor, p) g.known) cx cy
      centre = if p == g.pos then inner ++ [(cx, cy, arrow g.facing, MapPlayer)] else inner
      corners = [ (cx + dx, cy + dy, '+', MapWall) | dx <- [-2, 2], dy <- [-1, 1] ]
  in centre ++ corners
     ++ horizontal cx (cy - 1) (e North) ++ horizontal cx (cy + 1) (e South)
     ++ vertical (cx - 2) cy (e West) ++ vertical (cx + 2) cy (e East)

||| The characters of one visited cell at window position (i, j).
cellAt : Game -> Pos -> Int -> Int -> List MapCell
cellAt g p i j = if isOutdoor (currentLevel g) then outdoorCell g p i j else indoorCell g p i j

export
automap : Game -> List MapCell
automap g =
  concatMap cell [ (i, j) | j <- upTo (2 * radiusY + 1), i <- upTo (2 * radiusX + 1) ]
  where
    cell : (Int, Int) -> List MapCell
    cell (i, j) =
      let p = MkPos (g.pos.x + i - radiusX) (g.pos.y + j - radiusY)
      in if elem (g.floor, p) g.visited then cellAt g p i j else []

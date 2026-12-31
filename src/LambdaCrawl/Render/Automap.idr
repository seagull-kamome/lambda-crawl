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

||| The rows of a window reaching `ry` cells north and south.
public export
rowsFor : Int -> Int
rowsFor ry = 2 * (2 * ry + 1) + 1

public export
mapCols : Int
mapCols = 4 * (2 * radiusX + 1) + 1

public export
mapRows : Int
mapRows = rowsFor radiusY

public export
MapCell : Type
MapCell = (Int, Int, Char, MapRole)

arrow : Dir -> Char
arrow North = '^'
arrow East = '>'
arrow South = 'v'
arrow West = '<'

||| The letter of a barred door: men, women (F), young, old (O).
barGlyph : Bar -> Char
barGlyph Men = 'M'
barGlyph Women = 'F'
barGlyph Young = 'Y'
barGlyph Elder = 'O'

horizontal : Int -> Int -> Edge -> List MapCell
horizontal cx y Open = []
horizontal cx y Wall = [(cx - 1, y, '-', MapWall), (cx, y, '-', MapWall), (cx + 1, y, '-', MapWall)]
horizontal cx y Door = [(cx - 1, y, '-', MapWall), (cx, y, 'D', MapDoor), (cx + 1, y, '-', MapWall)]
horizontal cx y Locked = [(cx - 1, y, '-', MapWall), (cx, y, 'L', MapLock), (cx + 1, y, '-', MapWall)]
horizontal cx y Sealed = [(cx - 1, y, '-', MapWall), (cx, y, 'S', MapLock), (cx + 1, y, '-', MapWall)]
horizontal cx y (Barred b) = [(cx - 1, y, '-', MapWall), (cx, y, barGlyph b, MapLock), (cx + 1, y, '-', MapWall)]
horizontal cx y Gate = [(cx - 1, y, '-', MapWall), (cx, y, '#', MapLock), (cx + 1, y, '-', MapWall)]
horizontal cx y CogDoor = [(cx - 1, y, '-', MapWall), (cx, y, 'K', MapLock), (cx + 1, y, '-', MapWall)]
horizontal cx y RiddleDoor = [(cx - 1, y, '-', MapWall), (cx, y, '?', MapLock), (cx + 1, y, '-', MapWall)]

vertical : Int -> Int -> Edge -> List MapCell
vertical x cy Open = []
vertical x cy Wall = [(x, cy, '|', MapWall)]
vertical x cy Door = [(x, cy, 'D', MapDoor)]
vertical x cy Locked = [(x, cy, 'L', MapLock)]
vertical x cy Sealed = [(x, cy, 'S', MapLock)]
vertical x cy (Barred b) = [(x, cy, barGlyph b, MapLock)]
vertical x cy Gate = [(x, cy, '#', MapLock)]
vertical x cy CogDoor = [(x, cy, 'K', MapLock)]
vertical x cy RiddleDoor = [(x, cy, '?', MapLock)]

||| What the inside of a visited cell shows; a trap only once it is known.
||| Stairs take two columns, so they never look like the one-column arrow
||| of the party; the arrow goes on top of their right half.
feature : Feature -> (knownTrap : Bool) -> Int -> Int -> List MapCell
feature UpStairs _ cx cy = [(cx - 1, cy, '<', MapFeature), (cx, cy, '<', MapFeature)]
feature DownStairs _ cx cy = [(cx - 1, cy, '>', MapFeature), (cx, cy, '>', MapFeature)]
feature Chest _ cx cy = [(cx, cy, '$', MapFeature)]
feature Trap True cx cy = [(cx, cy, '^', MapTrap)]
feature Lair _ cx cy = [(cx, cy, 'W', MapTrap)]
feature SexFountain _ cx cy = [(cx, cy, 'f', MapFeature)]
feature YouthSpring _ cx cy = [(cx, cy, 'y', MapFeature)]
feature TimeRoom _ cx cy = [(cx, cy, '@', MapTrap)]
feature (Lever down) _ cx cy = [(cx, cy, if down then '\\' else '/', MapFeature)]
feature (Plate n down) _ cx cy = [(cx, cy, chr (48 + cast n), if down then MapFloor else MapFeature)]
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
barrierGlyph Building = 'B'
barrierGlyph Pines = 'P'
barrierGlyph Reeds = 'r'

||| A facility's door: its initial.
facilityGlyph : Facility -> Char
facilityGlyph Inn = 'I'
facilityGlyph Shop = 'S'
facilityGlyph Chapel = 'T'
facilityGlyph Tavern = 'P'
facilityGlyph Casino = 'C'
facilityGlyph Den = 'U'

groundGlyph : Ground -> Char
groundGlyph Meadow = '"'
groundGlyph ForestPath = ','
groundGlyph Boardwalk = '='
groundGlyph Sand = ':'
groundGlyph Road = '#'
groundGlyph Snow = 'w'
groundGlyph Marsh = 'm'
groundGlyph _ = '.'

||| Outdoors the terrain is per cell, so each cell is drawn whole, two
||| columns by one row, and the window reaches this far around the party
||| (13 by 11 cells, starting at column 1).
public export
outdoorRadiusX, outdoorRadiusY : Int
outdoorRadiusX = 6
outdoorRadiusY = 5

terrainAt : Level -> Pos -> Maybe Cell
terrainAt lv p =
  case lv.look of
    Outdoor cells => if p.x < 0 || p.y < 0 then Nothing
                     else getAt (cast p.y) cells >>= getAt (cast p.x)
    Indoor _ _ => Nothing

||| Outdoors a cell shows once the party has stood on it or next to it.
seenOutdoors : Game -> Pos -> Bool
seenOutdoors g p =
  any (\q => elem (g.floor, q) g.visited) (p :: map (\d => offset d p) [North, East, South, West])

||| One cell of the world map at window position (i, j): what blocks it,
||| or its ground, the town or an entrance.  The party's arrow takes the
||| right half of its cell.
outdoorCell : Game -> Pos -> Int -> Int -> List MapCell
outdoorCell g p i j =
  let x = 2 * i + 1
      two : Char -> MapRole -> List MapCell
      two c r = [(x, j, c, r), (x + 1, j, c, r)]
  in case terrainAt (currentLevel g) p of
       Nothing => []
       Just (Block b) => two (barrierGlyph b) MapWall
       Just (Walk ground) =>
         let base = case (facilityAt g.dungeon g.floor p, linkFrom g.dungeon g.floor p) of
                      (Just f, _) => two (facilityGlyph f) MapFeature
                      (_, Just (to, _)) => two (if isJust (townOf g.dungeon to) then 'H' else '*') MapFeature
                      _ => two (groundGlyph ground) MapFloor
         in if p == g.pos then base ++ [(x + 1, j, arrow g.facing, MapPlayer)] else base

outdoorMap : Int -> Game -> List MapCell
outdoorMap ry g =
  concatMap cell [ (i, j) | j <- upTo (2 * ry + 1), i <- upTo (2 * outdoorRadiusX + 1) ]
  where
    cell : (Int, Int) -> List MapCell
    cell (i, j) =
      let p = MkPos (g.pos.x + i - outdoorRadiusX) (g.pos.y + j - ry)
      in if seenOutdoors g p then outdoorCell g p i j else []

||| The characters of one visited indoor cell at window position (i, j).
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

||| The automap in a window of `rows` rows (at least `mapRows`): the more
||| rows, the farther north and south it reaches.  Indoors a cell takes two
||| rows, outdoors one.
export
automapIn : Int -> Game -> List MapCell
automapIn rows g =
  if isOutdoor (currentLevel g) then outdoorMap (max outdoorRadiusY ((rows - 1) `div` 2)) g else
  concatMap cell [ (i, j) | j <- upTo (2 * ry + 1), i <- upTo (2 * radiusX + 1) ]
  where
    ry : Int
    ry = max radiusY ((rows - 3) `div` 4)

    cell : (Int, Int) -> List MapCell
    cell (i, j) =
      let p = MkPos (g.pos.x + i - radiusX) (g.pos.y + j - ry)
      in if elem (g.floor, p) g.visited then indoorCell g p i j else []

||| The automap in its smallest window, `mapCols` x `mapRows`.
export
automap : Game -> List MapCell
automap = automapIn mapRows

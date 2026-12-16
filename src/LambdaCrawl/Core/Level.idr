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
|||     |.D.|      '|' and '-' are walls, 'D' a door, 'L' a locked door,
|||                ' ' an opening.
|||     + +-+
|||     |. .|
|||     +-+-+
|||
||| A cell is '.', or '<' and '>' for stairs up and down, '$' for a chest and
||| '^' for a trap; '%' is a spinner, '&' a warp, '!' a chute and '*' darkness;
||| 'f' is the fountain that changes a member's sex, 'y' the spring of youth
||| and '@' the room of time.  An edge 'M', 'F', 'Y' or 'O' lets through only
||| a party of men, women, the young or the old.
|||
||| The puzzles of the Clockwork Manor: an edge 'G' is a portcullis down and
||| 'g' one raised, 'K' a door that wants a brass cog and 'Q' a riddle door; a
||| cell 'l' is a lever up and 'j' one pulled down, '1' to '4' are plates to
||| step on in order ('5' to '8' once pressed) and 'x' a floor that drops
||| the portcullises behind the party.
|||
||| Neighbouring cells share the character of their common edge, so the
||| two sides of a wall can never disagree.  Opening a lock or a chest rewrites
||| the grid, so both sides see the change.
module LambdaCrawl.Core.Level

import Data.List
import LambdaCrawl.Core.Geometry
import public LambdaCrawl.Core.Terrain

%default total

||| Who may pass a barred door: the whole party must be men, women, young
||| or old.
public export
data Bar = Men | Women | Young | Elder

public export
Eq Bar where
  Men == Men = True
  Women == Women = True
  Young == Young = True
  Elder == Elder = True
  _ == _ = False

public export
Show Bar where
  show Men = "Men"
  show Women = "Women"
  show Young = "Young"
  show Elder = "Elder"

public export
data Edge = Open | Wall | Door | Locked | Sealed | Barred Bar | Gate | CogDoor | RiddleDoor

public export
Eq Edge where
  Open == Open = True
  Wall == Wall = True
  Door == Door = True
  Locked == Locked = True
  Sealed == Sealed = True
  Barred a == Barred b = a == b
  Gate == Gate = True
  CogDoor == CogDoor = True
  RiddleDoor == RiddleDoor = True
  _ == _ = False

public export
Show Edge where
  show Open = "Open"
  show Wall = "Wall"
  show Door = "Door"
  show Locked = "Locked"
  show Sealed = "Sealed"
  show (Barred b) = "Barred " ++ show b
  show Gate = "Gate"
  show CogDoor = "CogDoor"
  show RiddleDoor = "RiddleDoor"

public export
record Level where
  constructor MkLevel
  name : String
  width : Nat
  height : Nat
  grid : List (List Char)
  ||| Not part of the grid, and never saved.
  look : Look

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
edgeOf 'L' = Locked
edgeOf 'S' = Sealed
edgeOf 'M' = Barred Men
edgeOf 'F' = Barred Women
edgeOf 'Y' = Barred Young
edgeOf 'O' = Barred Elder
edgeOf 'G' = Gate
edgeOf 'g' = Open
edgeOf 'K' = CogDoor
edgeOf 'Q' = RiddleDoor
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
          else Right (MkLevel name (half cols) (half (length rows)) (map unpack rows) rock)

||| What lies on a cell.
public export
data Feature = Plain | UpStairs | DownStairs | Chest | Trap | Lair | Spinner | Warp | Chute | Dark
  | SexFountain | YouthSpring | TimeRoom
  | Lever Bool       -- pulled down or not
  | Plate Nat Bool   -- its number, pressed or not
  | Shutter

public export
Eq Feature where
  Plain == Plain = True
  UpStairs == UpStairs = True
  DownStairs == DownStairs = True
  Chest == Chest = True
  Trap == Trap = True
  Lair == Lair = True
  Spinner == Spinner = True
  Warp == Warp = True
  Chute == Chute = True
  Dark == Dark = True
  SexFountain == SexFountain = True
  YouthSpring == YouthSpring = True
  TimeRoom == TimeRoom = True
  Lever a == Lever b = a == b
  Plate m a == Plate n b = m == n && a == b
  Shutter == Shutter = True
  _ == _ = False

public export
Show Feature where
  show Plain = "Plain"
  show UpStairs = "UpStairs"
  show DownStairs = "DownStairs"
  show Chest = "Chest"
  show Trap = "Trap"
  show Lair = "Lair"
  show Spinner = "Spinner"
  show Warp = "Warp"
  show Chute = "Chute"
  show Dark = "Dark"
  show SexFountain = "SexFountain"
  show YouthSpring = "YouthSpring"
  show TimeRoom = "TimeRoom"
  show (Lever b) = "Lever " ++ show b
  show (Plate n b) = "Plate " ++ show n ++ " " ++ show b
  show Shutter = "Shutter"

featureOf : Char -> Feature
featureOf '<' = UpStairs
featureOf '>' = DownStairs
featureOf '$' = Chest
featureOf '^' = Trap
featureOf 'W' = Lair
featureOf '%' = Spinner
featureOf '&' = Warp
featureOf '!' = Chute
featureOf '*' = Dark
featureOf 'f' = SexFountain
featureOf 'y' = YouthSpring
featureOf '@' = TimeRoom
featureOf 'l' = Lever False
featureOf 'j' = Lever True
featureOf 'x' = Shutter
featureOf '1' = Plate 1 False
featureOf '2' = Plate 2 False
featureOf '3' = Plate 3 False
featureOf '4' = Plate 4 False
featureOf '5' = Plate 1 True
featureOf '6' = Plate 2 True
featureOf '7' = Plate 3 True
featureOf '8' = Plate 4 True
featureOf _ = Plain

export
featureAt : Level -> Pos -> Feature
featureAt lv p =
  if inside lv p then maybe Plain featureOf (charAt lv (2 * p.x + 1) (2 * p.y + 1)) else Plain

setNth : Nat -> (a -> a) -> List a -> List a
setNth _ _ [] = []
setNth Z f (x :: xs) = f x :: xs
setNth (S k) f (x :: xs) = x :: setNth k f xs

setChar : Int -> Int -> Char -> Level -> Level
setChar gx gy c lv =
  if gx < 0 || gy < 0 then lv
  else { grid $= setNth (cast gy) (setNth (cast gx) (const c)) } lv

||| Turn an edge of this kind into an ordinary door, seen from both sides.
openAs : Edge -> Pos -> Dir -> Level -> Level
openAs e p d lv =
  let (dx, dy) = vec d
  in if edgeAt lv p d == e then setChar (2 * p.x + 1 + dx) (2 * p.y + 1 + dy) 'D' lv else lv

||| Turn a locked edge into an ordinary door.
export
unlock : Pos -> Dir -> Level -> Level
unlock = openAs Locked

||| Turn a sealed edge into an ordinary door.
export
unseal : Pos -> Dir -> Level -> Level
unseal = openAs Sealed

||| Make a cell plain, e.g. after its chest is opened.
export
clearCell : Pos -> Level -> Level
clearCell p lv = if inside lv p then setChar (2 * p.x + 1) (2 * p.y + 1) '.' lv else lv

||| Write character `c` into cell `p`.
export
setCell : Pos -> Char -> Level -> Level
setCell p c lv = if inside lv p then setChar (2 * p.x + 1) (2 * p.y + 1) c lv else lv

edgeChar : Level -> Pos -> Dir -> Maybe Char
edgeChar lv p d = let (dx, dy) = vec d in charAt lv (2 * p.x + 1 + dx) (2 * p.y + 1 + dy)

||| Whether the edge is a raised portcullis.
export
gateUp : Level -> Pos -> Dir -> Bool
gateUp lv p d = edgeChar lv p d == Just 'g'

||| Raise (True) or drop a portcullis; any other edge stays as it is.
export
setGate : Bool -> Pos -> Dir -> Level -> Level
setGate up p d lv =
  let (dx, dy) = vec d
      put = \c => setChar (2 * p.x + 1 + dx) (2 * p.y + 1 + dy) c lv
  in case edgeChar lv p d of
       Just 'G' => if up then put 'g' else lv
       Just 'g' => if up then lv else put 'G'
       _ => lv

||| Raise a portcullis that is down, drop one that is up.
export
flipGate : Pos -> Dir -> Level -> Level
flipGate p d lv = setGate (not (gateUp lv p d)) p d lv

||| A brass cog fitted: the cog door becomes an ordinary door.
export
fitCog : Pos -> Dir -> Level -> Level
fitCog = openAs CogDoor

||| A riddle answered: the riddle door becomes an ordinary door.
export
solveRiddle : Pos -> Dir -> Level -> Level
solveRiddle = openAs RiddleDoor

||| Every cell with this feature, row by row.
export
findAll : Feature -> Level -> List Pos
findAll f lv =
  [ MkPos x y | y <- map cast (range lv.height), x <- map cast (range lv.width)
              , featureAt lv (MkPos x y) == f ]
  where
    range : Nat -> List Nat
    range Z = []
    range (S k) = range k ++ [k]

||| Stairs and tricks the definition `orig` has where `saved` shows a plain
||| cell, as in a save made before they were added.
export
restoreStairs : Level -> Level -> Level
restoreStairs orig saved = foldl put saved (concatMap (\f => findAll f orig) ([UpStairs, DownStairs, Spinner, Warp, Chute, Dark, SexFountain, YouthSpring, TimeRoom, Shutter, Lever False, Lever True]
                                                    ++ [Plate n b | n <- [1 .. 4], b <- [False, True]]))
  where
    put : Level -> Pos -> Level
    put lv p =
      if featureAt lv p /= Plain then lv else
      maybe lv (\c => setChar (2 * p.x + 1) (2 * p.y + 1) c lv) (charAt orig (2 * p.x + 1) (2 * p.y + 1))

cellAt : List (List Cell) -> Pos -> Maybe Cell
cellAt cells p = if p.x < 0 || p.y < 0 then Nothing else nth (cast p.y) cells >>= nth (cast p.x)

||| The ground of cell `p`.
export
groundAt : Level -> Pos -> Ground
groundAt lv p =
  case lv.look of
    Indoor g _ => g
    Outdoor cells => case cellAt cells p of
                       Just (Walk g) => g
                       _ => Meadow

||| What a wall on side `d` of cell `p` is made of: outdoors, the terrain
||| of the cell beyond it, mountains beyond the edge of the world.
export
barrierAt : Level -> Pos -> Dir -> Barrier
barrierAt lv p d =
  case lv.look of
    Indoor _ b => b
    Outdoor cells => case cellAt cells (offset d p) of
                       Just (Block b) => b
                       Just (Walk _) => Hedge
                       Nothing => Mountain

export
isOutdoor : Level -> Bool
isOutdoor lv = case lv.look of
  Outdoor _ => True
  _ => False

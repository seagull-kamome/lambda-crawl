||| What the game world is made of besides its maps: items, chest contents,
||| where each map is, how the maps are linked, and where the party starts.
module LambdaCrawl.Core.Dungeon

import Data.List
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level
import LambdaCrawl.Core.Monster

%default total

public export
data Item = Potion | IronKey | Orb | Gear GearKind

public export
Eq Item where
  Potion == Potion = True
  IronKey == IronKey = True
  Orb == Orb = True
  Gear a == Gear b = a == b
  _ == _ = False

public export
Show Item where
  show Potion = "Potion"
  show IronKey = "IronKey"
  show Orb = "Orb"
  show (Gear k) = "Gear " ++ show k

export
itemPrice : Item -> Nat
itemPrice Potion = 25
itemPrice (Gear k) = gearPrice k
itemPrice _ = 0

||| What the shop at the entrance sells, in menu order.
export
shopStock : List Item
shopStock = [Potion, Gear Dagger, Gear Mace, Gear Leather, Gear Sword, Gear ChainMail]

public export
data Loot = Gold Nat | Found Item

public export
record ChestSpec where
  constructor MkChest
  loot : Loot
  trapped : Bool

public export
data Site = Labyrinth | Temple

public export
Eq Site where
  Labyrinth == Labyrinth = True
  Temple == Temple = True
  _ == _ = False

public export
Show Site where
  show Labyrinth = "Labyrinth"
  show Temple = "Temple"

||| Where a map is: the outside world, or a floor of a dungeon (0 = the
||| first floor below ground).
public export
data Place = Overworld | Depth Site Nat

public export
Eq Place where
  Overworld == Overworld = True
  Depth s n == Depth t m = s == t && n == m
  _ == _ = False

public export
Show Place where
  show Overworld = "Overworld"
  show (Depth s n) = "Depth " ++ show s ++ " " ++ show n

||| Maps are numbered by their position in `floors`; `places` and
||| `monsters` go with them.
public export
record Dungeon where
  constructor MkDungeon
  floors : List Level
  ||| The contents of every chest, by map and cell.
  chests : List (Nat, Pos, ChestSpec)
  ||| The map, cell and facing a new game starts at.
  start : (Nat, Pos, Dir)
  ||| Where the party rests, revives the dead and shops.
  town : (Nat, Pos)
  ||| Stairs and entrances: stepping on the first cell and pressing Enter
  ||| leads to the second.  Each way is listed.
  links : List ((Nat, Pos), (Nat, Pos))
  places : List Place
  ||| The monsters that roam each map.
  monsters : List (List MonsterKind)

export
chestAt : Dungeon -> Nat -> Pos -> Maybe ChestSpec
chestAt d f p = go d.chests
  where
    go : List (Nat, Pos, ChestSpec) -> Maybe ChestSpec
    go [] = Nothing
    go ((f', p', c) :: rest) = if f == f' && p == p' then Just c else go rest

||| Where the stairs or the entrance on this cell lead.
export
linkFrom : Dungeon -> Nat -> Pos -> Maybe (Nat, Pos)
linkFrom d f p = lookup (f, p) d.links

export
placeOf : Dungeon -> Nat -> Place
placeOf d f = maybe Overworld id (getAt f d.places)

export
monstersOn : Dungeon -> Nat -> List MonsterKind
monstersOn d f = maybe [Slime] id (getAt f d.monsters)

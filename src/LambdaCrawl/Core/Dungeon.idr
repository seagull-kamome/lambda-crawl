||| What a dungeon is made of besides its floors: items, chest contents
||| and the place the party starts.
module LambdaCrawl.Core.Dungeon

import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level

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
record Dungeon where
  constructor MkDungeon
  ||| Floor 0 is the top one; its up stairs are the entrance.
  floors : List Level
  ||| The contents of every chest, by floor and cell.
  chests : List (Nat, Pos, ChestSpec)
  start : (Pos, Dir)

export
chestAt : Dungeon -> Nat -> Pos -> Maybe ChestSpec
chestAt d f p = go d.chests
  where
    go : List (Nat, Pos, ChestSpec) -> Maybe ChestSpec
    go [] = Nothing
    go ((f', p', c) :: rest) = if f == f' && p == p' then Just c else go rest

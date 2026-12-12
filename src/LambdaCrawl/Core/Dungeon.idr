||| What a dungeon is made of besides its floors: items, chest contents
||| and the place the party starts.
module LambdaCrawl.Core.Dungeon

import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level

%default total

public export
data Item = Potion | IronKey | Orb

public export
Eq Item where
  Potion == Potion = True
  IronKey == IronKey = True
  Orb == Orb = True
  _ == _ = False

public export
Show Item where
  show Potion = "Potion"
  show IronKey = "IronKey"
  show Orb = "Orb"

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

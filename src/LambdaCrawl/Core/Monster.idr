||| The monsters and their numbers.  The names live in `App.Text`.
module LambdaCrawl.Core.Monster

import LambdaCrawl.Core.Rng

%default total

public export
data MonsterKind = Slime | GiantRat | Kobold | Skeleton

public export
Eq MonsterKind where
  Slime == Slime = True
  GiantRat == GiantRat = True
  Kobold == Kobold = True
  Skeleton == Skeleton = True
  _ == _ = False

public export
Show MonsterKind where
  show Slime = "Slime"
  show GiantRat = "GiantRat"
  show Kobold = "Kobold"
  show Skeleton = "Skeleton"

public export
record MonsterStats where
  constructor MkMonsterStats
  hitDice : Dice
  ac : Int
  toHit : Int
  damage : Dice
  speed : Int
  ||| The smallest and largest size of a group.
  minCount, maxCount : Nat
  xp : Nat
  gold : Nat

export
stats : MonsterKind -> MonsterStats
stats Slime = MkMonsterStats (MkDice 2 4 0) 8 1 (MkDice 1 3 0) 1 1 4 8 3
stats GiantRat = MkMonsterStats (MkDice 1 6 1) 11 2 (MkDice 1 4 0) 5 2 5 10 2
stats Kobold = MkMonsterStats (MkDice 2 6 0) 12 3 (MkDice 1 6 0) 3 1 3 15 8
stats Skeleton = MkMonsterStats (MkDice 2 8 0) 13 4 (MkDice 1 8 0) 2 1 2 25 12

||| The monsters met on the first floor.
export
floor1Monsters : List MonsterKind
floor1Monsters = [Slime, GiantRat, Kobold, Skeleton]

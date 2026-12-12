||| Weapons and armour.  Each member wields at most one weapon and wears at
||| most one piece of armour; they add to the class's base numbers.
module LambdaCrawl.Core.Gear

%default total

public export
data GearKind = Dagger | Mace | Sword | Leather | ChainMail | Cloak

public export
Eq GearKind where
  Dagger == Dagger = True
  Mace == Mace = True
  Sword == Sword = True
  Leather == Leather = True
  ChainMail == ChainMail = True
  Cloak == Cloak = True
  _ == _ = False

public export
Show GearKind where
  show Dagger = "Dagger"
  show Mace = "Mace"
  show Sword = "Sword"
  show Leather = "Leather"
  show ChainMail = "ChainMail"
  show Cloak = "Cloak"

export
isWeapon : GearKind -> Bool
isWeapon Dagger = True
isWeapon Mace = True
isWeapon Sword = True
isWeapon _ = False

export
hitBonus : GearKind -> Int
hitBonus Mace = 1
hitBonus Sword = 2
hitBonus _ = 0

export
damageBonus : GearKind -> Int
damageBonus Dagger = 1
damageBonus Mace = 2
damageBonus Sword = 3
damageBonus _ = 0

export
acBonus : GearKind -> Int
acBonus Leather = 2
acBonus ChainMail = 4
acBonus Cloak = 3
acBonus _ = 0

export
gearPrice : GearKind -> Nat
gearPrice Dagger = 20
gearPrice Mace = 60
gearPrice Sword = 120
gearPrice Leather = 40
gearPrice ChainMail = 150
gearPrice Cloak = 300

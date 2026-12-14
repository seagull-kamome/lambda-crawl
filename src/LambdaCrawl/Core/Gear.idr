||| Weapons and armour.  Each member wields at most one weapon and wears at
||| most one piece of armour; they add to the class's base numbers.
module LambdaCrawl.Core.Gear

%default total

public export
data GearKind = Dagger | Mace | Sword | Leather | ChainMail | Cloak | FlameSword | HolyMace | Mithril
  | CoralMail | RuneBlade

public export
Eq GearKind where
  Dagger == Dagger = True
  Mace == Mace = True
  Sword == Sword = True
  Leather == Leather = True
  ChainMail == ChainMail = True
  Cloak == Cloak = True
  FlameSword == FlameSword = True
  HolyMace == HolyMace = True
  Mithril == Mithril = True
  CoralMail == CoralMail = True
  RuneBlade == RuneBlade = True
  _ == _ = False

public export
Show GearKind where
  show Dagger = "Dagger"
  show Mace = "Mace"
  show Sword = "Sword"
  show Leather = "Leather"
  show ChainMail = "ChainMail"
  show Cloak = "Cloak"
  show FlameSword = "FlameSword"
  show HolyMace = "HolyMace"
  show Mithril = "Mithril"
  show CoralMail = "CoralMail"
  show RuneBlade = "RuneBlade"

||| Everything there is, in the order the save lists it.
export
allGear : List GearKind
allGear = [Dagger, Mace, Sword, Leather, ChainMail, Cloak, FlameSword, HolyMace, Mithril, CoralMail, RuneBlade]

export
isWeapon : GearKind -> Bool
isWeapon Dagger = True
isWeapon Mace = True
isWeapon Sword = True
isWeapon FlameSword = True
isWeapon HolyMace = True
isWeapon RuneBlade = True
isWeapon _ = False

export
hitBonus : GearKind -> Int
hitBonus Mace = 1
hitBonus Sword = 2
hitBonus FlameSword = 3
hitBonus HolyMace = 2
hitBonus RuneBlade = 4
hitBonus _ = 0

export
damageBonus : GearKind -> Int
damageBonus Dagger = 1
damageBonus Mace = 2
damageBonus Sword = 3
damageBonus FlameSword = 5
damageBonus HolyMace = 3
damageBonus RuneBlade = 6
damageBonus _ = 0

export
acBonus : GearKind -> Int
acBonus Leather = 2
acBonus ChainMail = 4
acBonus Cloak = 3
acBonus Mithril = 6
acBonus CoralMail = 5
acBonus _ = 0

export
gearPrice : GearKind -> Nat
gearPrice Dagger = 20
gearPrice Mace = 60
gearPrice Sword = 120
gearPrice Leather = 40
gearPrice ChainMail = 150
gearPrice Cloak = 300
gearPrice FlameSword = 800
gearPrice HolyMace = 600
gearPrice Mithril = 1000
gearPrice CoralMail = 600
gearPrice RuneBlade = 1500

||| Weapons and armour.  Each member has four slots (a weapon, body
||| armour, a shield and a helm) with at most one piece in each; they add to
||| the class's base numbers.
module LambdaCrawl.Core.Gear

%default total

public export
data GearKind = Dagger | Mace | Sword | Leather | ChainMail | Cloak | FlameSword | HolyMace | Mithril
  | CoralMail | RuneBlade
  | SmallShield | LargeShield | MirrorShield | LeatherCap | IronHelm | MithrilHelm
  | OakStaff | MageStaff | ThiefDagger | Katana | LordPlate | Shuriken
  | CursedBlade | CursedMail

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
  SmallShield == SmallShield = True
  LargeShield == LargeShield = True
  MirrorShield == MirrorShield = True
  LeatherCap == LeatherCap = True
  IronHelm == IronHelm = True
  MithrilHelm == MithrilHelm = True
  OakStaff == OakStaff = True
  MageStaff == MageStaff = True
  ThiefDagger == ThiefDagger = True
  Katana == Katana = True
  LordPlate == LordPlate = True
  Shuriken == Shuriken = True
  CursedBlade == CursedBlade = True
  CursedMail == CursedMail = True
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
  show SmallShield = "SmallShield"
  show LargeShield = "LargeShield"
  show MirrorShield = "MirrorShield"
  show LeatherCap = "LeatherCap"
  show IronHelm = "IronHelm"
  show MithrilHelm = "MithrilHelm"
  show OakStaff = "OakStaff"
  show MageStaff = "MageStaff"
  show ThiefDagger = "ThiefDagger"
  show Katana = "Katana"
  show LordPlate = "LordPlate"
  show Shuriken = "Shuriken"
  show CursedBlade = "CursedBlade"
  show CursedMail = "CursedMail"

||| Everything there is, in the order the save lists it.
export
allGear : List GearKind
allGear = [ Dagger, Mace, Sword, Leather, ChainMail, Cloak, FlameSword, HolyMace, Mithril, CoralMail, RuneBlade
          , SmallShield, LargeShield, MirrorShield, LeatherCap, IronHelm, MithrilHelm, OakStaff, MageStaff, ThiefDagger, Katana, LordPlate, Shuriken, CursedBlade, CursedMail ]

||| Where a piece of gear is worn.
public export
data Slot = Hand | Body | Arm | Head

public export
Eq Slot where
  Hand == Hand = True
  Body == Body = True
  Arm == Arm = True
  Head == Head = True
  _ == _ = False

public export
Show Slot where
  show Hand = "Hand"
  show Body = "Body"
  show Arm = "Arm"
  show Head = "Head"

||| The slots in the order the member's screen lists them.
export
allSlots : List Slot
allSlots = [Hand, Body, Arm, Head]

export
slotOf : GearKind -> Slot
slotOf Dagger = Hand
slotOf Mace = Hand
slotOf Sword = Hand
slotOf FlameSword = Hand
slotOf HolyMace = Hand
slotOf RuneBlade = Hand
slotOf OakStaff = Hand
slotOf MageStaff = Hand
slotOf ThiefDagger = Hand
slotOf Katana = Hand
slotOf Shuriken = Hand
slotOf CursedBlade = Hand
slotOf SmallShield = Arm
slotOf LargeShield = Arm
slotOf MirrorShield = Arm
slotOf LeatherCap = Head
slotOf IronHelm = Head
slotOf MithrilHelm = Head
slotOf _ = Body

export
isWeapon : GearKind -> Bool
isWeapon k = slotOf k == Hand

||| The SP a weapon adds to a caster's most SP.
export
spBonus : GearKind -> Nat
spBonus MageStaff = 2
spBonus _ = 0

export
hitBonus : GearKind -> Int
hitBonus Mace = 1
hitBonus Sword = 2
hitBonus FlameSword = 3
hitBonus HolyMace = 2
hitBonus RuneBlade = 4
hitBonus OakStaff = 1
hitBonus MageStaff = 1
hitBonus ThiefDagger = 4
hitBonus Katana = 5
hitBonus Shuriken = 5
hitBonus CursedBlade = -3
hitBonus _ = 0

export
damageBonus : GearKind -> Int
damageBonus Dagger = 1
damageBonus Mace = 2
damageBonus Sword = 3
damageBonus FlameSword = 5
damageBonus HolyMace = 3
damageBonus RuneBlade = 6
damageBonus OakStaff = 1
damageBonus MageStaff = 2
damageBonus ThiefDagger = 2
damageBonus Katana = 6
damageBonus Shuriken = 4
damageBonus _ = 0

export
acBonus : GearKind -> Int
acBonus Leather = 2
acBonus ChainMail = 4
acBonus Cloak = 3
acBonus Mithril = 6
acBonus CoralMail = 5
acBonus SmallShield = 1
acBonus LargeShield = 2
acBonus MirrorShield = 3
acBonus LeatherCap = 1
acBonus IronHelm = 2
acBonus MithrilHelm = 3
acBonus LordPlate = 8
acBonus CursedMail = -2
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
gearPrice SmallShield = 50
gearPrice LargeShield = 200
gearPrice MirrorShield = 900
gearPrice LeatherCap = 30
gearPrice IronHelm = 180
gearPrice MithrilHelm = 800
gearPrice OakStaff = 40
gearPrice MageStaff = 700
gearPrice ThiefDagger = 250
gearPrice Katana = 1500
gearPrice LordPlate = 1500
gearPrice Shuriken = 1200
gearPrice CursedBlade = 800
gearPrice CursedMail = 600

||| A cursed piece cannot be taken off once worn.
export
cursed : GearKind -> Bool
cursed CursedBlade = True
cursed CursedMail = True
cursed _ = False

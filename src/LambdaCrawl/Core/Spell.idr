||| Spells: who knows them, what they cost and whom they touch.
module LambdaCrawl.Core.Spell

import LambdaCrawl.Core.Class

%default total

public export
data Spell = FireBolt | IronSkin | Thunder | Heal | Prayer | GreatHeal

public export
Eq Spell where
  FireBolt == FireBolt = True
  IronSkin == IronSkin = True
  Thunder == Thunder = True
  Heal == Heal = True
  Prayer == Prayer = True
  GreatHeal == GreatHeal = True
  _ == _ = False

public export
Show Spell where
  show FireBolt = "FireBolt"
  show IronSkin = "IronSkin"
  show Thunder = "Thunder"
  show Heal = "Heal"
  show Prayer = "Prayer"
  show GreatHeal = "GreatHeal"

||| Whom a spell is aimed at.  Only `OneAlly` needs a target from the
||| player; a foe is drawn when the spell goes off.
public export
data Aim = OneFoe | AllFoes | OneAlly | AllAllies

public export
Eq Aim where
  OneFoe == OneFoe = True
  AllFoes == AllFoes = True
  OneAlly == OneAlly = True
  AllAllies == AllAllies = True
  _ == _ = False

export
aim : Spell -> Aim
aim FireBolt = OneFoe
aim IronSkin = OneAlly
aim Thunder = AllFoes
aim Heal = OneAlly
aim Prayer = AllAllies
aim GreatHeal = AllAllies

export
spellClass : Spell -> Class
spellClass FireBolt = Mage
spellClass IronSkin = Mage
spellClass Thunder = Mage
spellClass _ = Priest

export
spellLevel : Spell -> Nat
spellLevel FireBolt = 1
spellLevel IronSkin = 2
spellLevel Thunder = 3
spellLevel Heal = 1
spellLevel Prayer = 2
spellLevel GreatHeal = 4

export
spellCost : Spell -> Nat
spellCost Thunder = 2
spellCost GreatHeal = 3
spellCost _ = 1

||| Whether the spell can be cast while exploring.
export
outsideBattle : Spell -> Bool
outsideBattle Heal = True
outsideBattle GreatHeal = True
outsideBattle _ = False

export
allSpells : List Spell
allSpells = [FireBolt, IronSkin, Thunder, Heal, Prayer, GreatHeal]

||| The spells a member of this class and level knows, in menu order.
export
knownSpells : Class -> Nat -> List Spell
knownSpells c l = filter (\s => spellClass s == c && spellLevel s <= l) allSpells

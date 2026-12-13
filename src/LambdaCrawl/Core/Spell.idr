||| Spells: who knows them, what they cost and whom they touch.
module LambdaCrawl.Core.Spell

import LambdaCrawl.Core.Class

%default total

public export
data Spell = FireBolt | IronSkin | Sleep | Thunder | Return | Heal | Prayer | Cure | GreatHeal

public export
Eq Spell where
  FireBolt == FireBolt = True
  IronSkin == IronSkin = True
  Sleep == Sleep = True
  Thunder == Thunder = True
  Return == Return = True
  Heal == Heal = True
  Prayer == Prayer = True
  Cure == Cure = True
  GreatHeal == GreatHeal = True
  _ == _ = False

public export
Show Spell where
  show FireBolt = "FireBolt"
  show IronSkin = "IronSkin"
  show Sleep = "Sleep"
  show Thunder = "Thunder"
  show Return = "Return"
  show Heal = "Heal"
  show Prayer = "Prayer"
  show Cure = "Cure"
  show GreatHeal = "GreatHeal"

||| Whom a spell is aimed at.  `OneFoe` is aimed at a group (the fire
||| bolt strikes one monster of it, the sleep mist the whole group);
||| `OneAlly` at a member.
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
aim Sleep = OneFoe
aim Thunder = AllFoes
aim Return = AllAllies
aim Heal = OneAlly
aim Prayer = AllAllies
aim Cure = OneAlly
aim GreatHeal = AllAllies

export
spellClass : Spell -> Class
spellClass FireBolt = Mage
spellClass IronSkin = Mage
spellClass Sleep = Mage
spellClass Thunder = Mage
spellClass Return = Mage
spellClass _ = Priest

export
spellLevel : Spell -> Nat
spellLevel FireBolt = 1
spellLevel IronSkin = 2
spellLevel Sleep = 2
spellLevel Thunder = 3
spellLevel Return = 4
spellLevel Heal = 1
spellLevel Prayer = 2
spellLevel Cure = 3
spellLevel GreatHeal = 4

export
spellCost : Spell -> Nat
spellCost Thunder = 2
spellCost Return = 3
spellCost GreatHeal = 3
spellCost _ = 1

||| Whether the spell can be cast while exploring.
export
outsideBattle : Spell -> Bool
outsideBattle Heal = True
outsideBattle GreatHeal = True
outsideBattle Cure = True
outsideBattle Return = True
outsideBattle _ = False

||| Whether the spell can be cast in battle.
export
battleSpell : Spell -> Bool
battleSpell Return = False
battleSpell _ = True

export
allSpells : List Spell
allSpells = [FireBolt, IronSkin, Sleep, Thunder, Return, Heal, Prayer, Cure, GreatHeal]

||| The spells a member of this class and level knows, in menu order.
export
knownSpells : Class -> Nat -> List Spell
knownSpells c l = filter (\s => spellClass s == c && spellLevel s <= l) allSpells

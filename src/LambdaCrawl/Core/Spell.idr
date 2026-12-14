||| Spells: who knows them, what they cost and whom they touch.
module LambdaCrawl.Core.Spell

import LambdaCrawl.Core.Class
import LambdaCrawl.Core.Rng

%default total

public export
data Spell = FireBolt | IronSkin | Sleep | Thunder | Return | Blizzard
           | Heal | Prayer | Cure | GreatHeal | Raise | HolyLight
           | DeepHeal | HealCircle | FullHeal | FullCircle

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
  Blizzard == Blizzard = True
  Raise == Raise = True
  HolyLight == HolyLight = True
  DeepHeal == DeepHeal = True
  HealCircle == HealCircle = True
  FullHeal == FullHeal = True
  FullCircle == FullCircle = True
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
  show Blizzard = "Blizzard"
  show Raise = "Raise"
  show HolyLight = "HolyLight"
  show DeepHeal = "DeepHeal"
  show HealCircle = "HealCircle"
  show FullHeal = "FullHeal"
  show FullCircle = "FullCircle"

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
aim Blizzard = AllFoes
aim Raise = OneAlly
aim HolyLight = AllFoes
aim DeepHeal = OneAlly
aim HealCircle = AllAllies
aim FullHeal = OneAlly
aim FullCircle = AllAllies

export
spellClass : Spell -> Class
spellClass FireBolt = Mage
spellClass IronSkin = Mage
spellClass Sleep = Mage
spellClass Thunder = Mage
spellClass Return = Mage
spellClass Blizzard = Mage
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
spellLevel GreatHeal = 6
spellLevel DeepHeal = 3
spellLevel HealCircle = 4
spellLevel FullHeal = 6
spellLevel FullCircle = 9
spellLevel Blizzard = 5
spellLevel Raise = 5
spellLevel HolyLight = 6

export
spellCost : Spell -> Nat
spellCost Thunder = 2
spellCost Return = 3
spellCost GreatHeal = 6
spellCost DeepHeal = 2
spellCost HealCircle = 3
spellCost FullHeal = 4
spellCost FullCircle = 9
spellCost Blizzard = 3
spellCost Raise = 4
spellCost HolyLight = 3
spellCost _ = 1

||| Whether the spell can be cast while exploring.
export
outsideBattle : Spell -> Bool
outsideBattle Heal = True
outsideBattle GreatHeal = True
outsideBattle DeepHeal = True
outsideBattle HealCircle = True
outsideBattle FullHeal = True
outsideBattle FullCircle = True
outsideBattle Cure = True
outsideBattle Return = True
outsideBattle Raise = True
outsideBattle _ = False

||| Whether the spell can be cast in battle.
export
battleSpell : Spell -> Bool
battleSpell Return = False
battleSpell Raise = False
battleSpell _ = True

export
allSpells : List Spell
allSpells = [ FireBolt, IronSkin, Sleep, Thunder, Return, Blizzard
            , Heal, Prayer, Cure, DeepHeal, HealCircle, Raise, HolyLight, FullHeal, GreatHeal, FullCircle ]

||| The spells a member of this class and level knows, in menu order.
export
knownSpells : Class -> Nat -> List Spell
knownSpells c l = filter (\s => spellClass s == c && spellLevel s <= l) allSpells

||| What a healing spell gives back to each member it touches, cast by a
||| caster of this level; `Just Nothing` heals fully, `Nothing` is no heal.
||| The spells for the whole party cost more SP than the same heal cast on
||| each member, so a full party heal is the dearest of all.
export
healDice : Spell -> Nat -> Maybe (Maybe Dice)
healDice Heal l = Just (Just (MkDice 1 8 (cast l)))
healDice DeepHeal l = Just (Just (MkDice 3 8 (cast l)))
healDice FullHeal _ = Just Nothing
healDice HealCircle _ = Just (Just (MkDice 1 8 0))
healDice GreatHeal l = Just (Just (MkDice 2 8 (cast l)))
healDice FullCircle _ = Just Nothing
healDice _ _ = Nothing

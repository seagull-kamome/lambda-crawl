||| Spells: who knows them, what they cost and whom they touch.
module LambdaCrawl.Core.Spell

import LambdaCrawl.Core.Class
import LambdaCrawl.Core.Rng

%default total

public export
data Spell = FireBolt | IronSkin | Sleep | Thunder | Return | Blizzard
           | Heal | Prayer | Cure | GreatHeal | Raise | HolyLight
           | DeepHeal | HealCircle | FullHeal | FullCircle | FlameLance | Inferno | Meteor
           | Weaken | Haste | Bless | Sanctuary | StoneCure | Clairvoyance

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
  FlameLance == FlameLance = True
  Inferno == Inferno = True
  Meteor == Meteor = True
  Weaken == Weaken = True
  Haste == Haste = True
  Bless == Bless = True
  Sanctuary == Sanctuary = True
  StoneCure == StoneCure = True
  Clairvoyance == Clairvoyance = True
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
  show FlameLance = "FlameLance"
  show Inferno = "Inferno"
  show Meteor = "Meteor"
  show Weaken = "Weaken"
  show Haste = "Haste"
  show Bless = "Bless"
  show Sanctuary = "Sanctuary"
  show StoneCure = "StoneCure"
  show Clairvoyance = "Clairvoyance"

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
aim FlameLance = OneFoe
aim Inferno = OneFoe
aim Meteor = AllFoes
aim Weaken = OneFoe
aim Haste = AllAllies
aim Bless = AllAllies
aim Sanctuary = AllAllies
aim StoneCure = OneAlly
aim Clairvoyance = AllAllies

export
spellClass : Spell -> Class
spellClass FireBolt = Mage
spellClass IronSkin = Mage
spellClass Sleep = Mage
spellClass Thunder = Mage
spellClass Return = Mage
spellClass Blizzard = Mage
spellClass FlameLance = Mage
spellClass Inferno = Mage
spellClass Meteor = Mage
spellClass Weaken = Mage
spellClass Haste = Mage
spellClass Clairvoyance = Mage
spellClass _ = Priest

export
spellLevel : Spell -> Nat
spellLevel FireBolt = 1
spellLevel IronSkin = 2
spellLevel Sleep = 2
spellLevel Thunder = 4
spellLevel FlameLance = 3
spellLevel Inferno = 6
spellLevel Meteor = 9
spellLevel Weaken = 3
spellLevel Haste = 4
spellLevel Bless = 3
spellLevel Sanctuary = 4
spellLevel Return = 4
spellLevel Heal = 1
spellLevel Prayer = 2
spellLevel Cure = 3
spellLevel GreatHeal = 6
spellLevel DeepHeal = 3
spellLevel HealCircle = 4
spellLevel FullHeal = 6
spellLevel FullCircle = 9
spellLevel Blizzard = 6
spellLevel Raise = 5
spellLevel StoneCure = 5
spellLevel Clairvoyance = 5
spellLevel HolyLight = 6

export
spellCost : Spell -> Nat
spellCost Thunder = 3
spellCost FlameLance = 2
spellCost Inferno = 4
spellCost Meteor = 9
spellCost Weaken = 2
spellCost Haste = 2
spellCost Bless = 2
spellCost Sanctuary = 2
spellCost Return = 3
spellCost GreatHeal = 6
spellCost DeepHeal = 2
spellCost HealCircle = 3
spellCost FullHeal = 4
spellCost FullCircle = 9
spellCost Blizzard = 6
spellCost Raise = 4
spellCost StoneCure = 3
spellCost Clairvoyance = 3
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
outsideBattle Sanctuary = True
outsideBattle StoneCure = True
outsideBattle Clairvoyance = True
outsideBattle _ = False

||| Whether the spell can be cast in battle.
export
battleSpell : Spell -> Bool
battleSpell Return = False
battleSpell Raise = False
battleSpell Sanctuary = False
battleSpell Clairvoyance = False
battleSpell _ = True

export
allSpells : List Spell
allSpells = [ FireBolt, IronSkin, Sleep, FlameLance, Weaken, Thunder, Haste, Return, Clairvoyance, Inferno, Blizzard, Meteor
            , Heal, Prayer, Cure, DeepHeal, Bless, HealCircle, Sanctuary, Raise, StoneCure, HolyLight, FullHeal, GreatHeal, FullCircle ]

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

||| What an attack spell deals to each monster it strikes.  A spell for
||| every foe deals what the spell for one of the same step does, for two
||| or three times the SP and a higher level.
export
blastDice : Spell -> Maybe Dice
blastDice FireBolt = Just (MkDice 2 6 0)
blastDice FlameLance = Just (MkDice 4 6 0)
blastDice Inferno = Just (MkDice 8 6 0)
blastDice Thunder = Just (MkDice 2 6 0)
blastDice Blizzard = Just (MkDice 4 6 0)
blastDice Meteor = Just (MkDice 8 6 0)
blastDice HolyLight = Just (MkDice 3 8 0)
blastDice _ = Nothing

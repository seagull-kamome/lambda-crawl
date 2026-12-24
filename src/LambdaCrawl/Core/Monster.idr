||| The monsters and their numbers.  The names live in `App.Text`.
module LambdaCrawl.Core.Monster

import LambdaCrawl.Core.Rng

%default total

public export
data MonsterKind = Slime | GiantRat | Kobold | Skeleton | Bat | Zombie | Ogre
                 | Wraith | Troll | Salamander | DarkMage | Dragon
                 | Lizardman | Yeti | Mummy | Golem | DeathKnight | FireGiant | TimeWraith
                 | Automaton | CogSpider | Watchman | Ghoul | Werewolf
                 | Succubus | Incubus
                 | RatKing | DrownedCaptain | Pharaoh | LizardKing | YetiKing
                 | IronColossus | SpringKeeper | FrostKnight | Archmage | FlameKing

public export
Eq MonsterKind where
  Slime == Slime = True
  GiantRat == GiantRat = True
  Kobold == Kobold = True
  Skeleton == Skeleton = True
  Bat == Bat = True
  Zombie == Zombie = True
  Ogre == Ogre = True
  Wraith == Wraith = True
  Troll == Troll = True
  Salamander == Salamander = True
  DarkMage == DarkMage = True
  TimeWraith == TimeWraith = True
  Automaton == Automaton = True
  CogSpider == CogSpider = True
  Watchman == Watchman = True
  Ghoul == Ghoul = True
  Werewolf == Werewolf = True
  Dragon == Dragon = True
  Lizardman == Lizardman = True
  Yeti == Yeti = True
  Mummy == Mummy = True
  Golem == Golem = True
  DeathKnight == DeathKnight = True
  FireGiant == FireGiant = True
  Succubus == Succubus = True
  Incubus == Incubus = True
  RatKing == RatKing = True
  DrownedCaptain == DrownedCaptain = True
  Pharaoh == Pharaoh = True
  LizardKing == LizardKing = True
  YetiKing == YetiKing = True
  IronColossus == IronColossus = True
  SpringKeeper == SpringKeeper = True
  FrostKnight == FrostKnight = True
  Archmage == Archmage = True
  FlameKing == FlameKing = True
  _ == _ = False

public export
Show MonsterKind where
  show Slime = "Slime"
  show GiantRat = "GiantRat"
  show Kobold = "Kobold"
  show Skeleton = "Skeleton"
  show Bat = "Bat"
  show Zombie = "Zombie"
  show Ogre = "Ogre"
  show Wraith = "Wraith"
  show Troll = "Troll"
  show Salamander = "Salamander"
  show DarkMage = "DarkMage"
  show TimeWraith = "TimeWraith"
  show Automaton = "Automaton"
  show CogSpider = "CogSpider"
  show Watchman = "Watchman"
  show Ghoul = "Ghoul"
  show Werewolf = "Werewolf"
  show Dragon = "Dragon"
  show Lizardman = "Lizardman"
  show Yeti = "Yeti"
  show Mummy = "Mummy"
  show Golem = "Golem"
  show DeathKnight = "DeathKnight"
  show FireGiant = "FireGiant"
  show Succubus = "Succubus"
  show Incubus = "Incubus"
  show RatKing = "RatKing"
  show DrownedCaptain = "DrownedCaptain"
  show Pharaoh = "Pharaoh"
  show LizardKing = "LizardKing"
  show YetiKing = "YetiKing"
  show IronColossus = "IronColossus"
  show SpringKeeper = "SpringKeeper"
  show FrostKnight = "FrostKnight"
  show Archmage = "Archmage"
  show FlameKing = "FlameKing"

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
stats Bat = MkMonsterStats (MkDice 1 8 0) 13 3 (MkDice 1 4 0) 7 2 5 14 1
stats Zombie = MkMonsterStats (MkDice 3 6 0) 10 3 (MkDice 1 8 0) 0 1 4 22 6
stats Ogre = MkMonsterStats (MkDice 4 8 0) 13 5 (MkDice 2 6 0) 2 1 2 60 40
stats Wraith = MkMonsterStats (MkDice 3 8 0) 14 5 (MkDice 1 6 0) 5 1 3 70 20
stats Troll = MkMonsterStats (MkDice 5 8 0) 13 6 (MkDice 2 6 0) 2 1 2 110 50
stats Salamander = MkMonsterStats (MkDice 4 8 0) 14 5 (MkDice 1 8 0) 4 1 3 90 30
stats DarkMage = MkMonsterStats (MkDice 3 6 0) 12 3 (MkDice 1 4 0) 6 1 2 100 80
stats TimeWraith = MkMonsterStats (MkDice 4 8 0) 14 5 (MkDice 1 8 0) 5 1 3 120 60
stats Automaton = MkMonsterStats (MkDice 5 8 0) 16 6 (MkDice 1 10 0) 2 1 3 130 70
stats CogSpider = MkMonsterStats (MkDice 3 8 0) 15 5 (MkDice 1 6 0) 6 2 4 70 25
stats Watchman = MkMonsterStats (MkDice 3 8 0) 14 4 (MkDice 1 8 1) 3 2 4 45 30
stats Ghoul = MkMonsterStats (MkDice 3 8 0) 12 4 (MkDice 1 6 1) 3 1 3 40 15
stats Werewolf = MkMonsterStats (MkDice 5 8 0) 15 6 (MkDice 2 6 1) 6 1 2 120 40
stats Lizardman = MkMonsterStats (MkDice 3 8 0) 14 4 (MkDice 1 8 1) 4 1 3 50 25
stats Yeti = MkMonsterStats (MkDice 5 8 0) 13 6 (MkDice 2 6 0) 3 1 2 100 30
stats Mummy = MkMonsterStats (MkDice 4 8 0) 12 5 (MkDice 1 10 0) 1 1 3 80 40
stats Golem = MkMonsterStats (MkDice 6 8 0) 16 6 (MkDice 2 6 0) 1 1 1 140 60
stats DeathKnight = MkMonsterStats (MkDice 6 8 4) 17 7 (MkDice 2 8 0) 4 1 2 200 120
stats FireGiant = MkMonsterStats (MkDice 8 8 0) 15 8 (MkDice 3 6 0) 3 1 1 260 150
stats Dragon = MkMonsterStats (MkDice 24 10 40) 16 8 (MkDice 2 8 0) 5 1 1 1200 500
stats Succubus = MkMonsterStats (MkDice 6 8 0) 15 7 (MkDice 1 8 0) 6 1 2 140 60
stats Incubus = MkMonsterStats (MkDice 6 8 0) 15 7 (MkDice 1 8 0) 6 1 2 140 60
stats RatKing = MkMonsterStats (MkDice 30 8 0) 12 6 (MkDice 2 6 2) 5 1 1 300 150
stats DrownedCaptain = MkMonsterStats (MkDice 30 8 0) 13 7 (MkDice 2 8 1) 2 1 1 450 250
stats Pharaoh = MkMonsterStats (MkDice 30 8 10) 14 8 (MkDice 2 10 0) 2 1 1 600 400
stats LizardKing = MkMonsterStats (MkDice 32 8 0) 15 8 (MkDice 2 8 1) 5 1 1 600 350
stats YetiKing = MkMonsterStats (MkDice 32 8 10) 15 8 (MkDice 2 10 0) 3 1 1 800 450
stats IronColossus = MkMonsterStats (MkDice 18 8 20) 17 7 (MkDice 2 8 0) 1 1 1 900 500
stats SpringKeeper = MkMonsterStats (MkDice 40 8 20) 15 10 (MkDice 3 8 2) 5 1 1 1100 600
stats FrostKnight = MkMonsterStats (MkDice 42 8 20) 18 10 (MkDice 3 8 2) 4 1 1 1300 700
stats Archmage = MkMonsterStats (MkDice 50 8 0) 16 10 (MkDice 3 8 2) 7 1 1 1300 800
stats FlameKing = MkMonsterStats (MkDice 34 8 30) 16 10 (MkDice 3 8 0) 3 1 1 1600 900

||| Every kind, from the weakest to the dragon: the order of the monster book.
export
allMonsters : List MonsterKind
allMonsters = [ Slime, GiantRat, Bat, Kobold, Zombie, Skeleton, Ghoul, Watchman, Lizardman, Ogre
              , CogSpider, Wraith, Mummy, Salamander, Yeti, DarkMage, Troll, TimeWraith, Werewolf
              , Automaton, Golem, DeathKnight, FireGiant, Succubus, Incubus
              , RatKing, DrownedCaptain, Pharaoh, LizardKing, YetiKing, IronColossus, SpringKeeper
              , FrostKnight, Archmage, FlameKing, Dragon ]

||| The guardian of a dungeon's deepest floor fights as the kind it is a
||| greater one of; every other kind is its own.
export
baseKind : MonsterKind -> MonsterKind
baseKind RatKing = GiantRat
baseKind DrownedCaptain = Zombie
baseKind Pharaoh = Mummy
baseKind LizardKing = Lizardman
baseKind YetiKing = Yeti
baseKind IronColossus = Golem
baseKind SpringKeeper = TimeWraith
baseKind FrostKnight = DeathKnight
baseKind Archmage = DarkMage
baseKind FlameKing = FireGiant
baseKind k = k

||| The guardians: one waits on the deepest floor of each of ten dungeons.
export
guardian : MonsterKind -> Bool
guardian k = baseKind k /= k

||| The undead: they never sleep, and holy things hurt them more.
export
undead : MonsterKind -> Bool
undead DrownedCaptain = True
undead Pharaoh = True
undead SpringKeeper = True
undead FrostKnight = True
undead Skeleton = True
undead Zombie = True
undead Wraith = True
undead TimeWraith = True
undead Mummy = True
undead DeathKnight = True
undead _ = False

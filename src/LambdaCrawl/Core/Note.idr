||| Things that happened, for the message log.  They carry names and
||| numbers; `App.Text` turns them into sentences, so the core stays free of
||| any language.
module LambdaCrawl.Core.Note

import LambdaCrawl.Core.Race
import LambdaCrawl.Core.Level
import LambdaCrawl.Core.Class
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Quest
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Spell
import LambdaCrawl.Core.Casino
import LambdaCrawl.Core.Clock

%default total

public export
data Note
  = Bumped
  | ThroughDoor
  | Encounter (List (MonsterKind, Nat)) -- groups of these sizes appear
  | Hit String MonsterKind Int        -- member hits monster for damage
  | Miss String MonsterKind
  | SpellCast String Spell           -- a member casts a spell
  | FoeHurt MonsterKind Int          -- a spell hurts a monster
  | Healed String Int                -- a member regains HP
  | Warded String Int                -- a member's AC rises for the battle
  | PartyWarded Int
  | Slept MonsterKind Nat            -- this many of a group fell asleep
  | Poisoned String
  | Paralyzed String
  | Cured String
  | Returned                         -- by the spell, to the town
  | Fizzled String                   -- the target had fallen
  | CannotCast String Spell
  | Slain MonsterKind
  | FoeHit MonsterKind String Int     -- monster hits member for damage
  | FoeMiss MonsterKind String
  | Fallen String                     -- a member dies
  | Escaped
  | NoEscape
  | Victory Nat Nat                   -- experience for each survivor, gold
  | LevelUp String Nat
  | Grew String Nat                  -- an ability (in screen order) went up
  | Withered String Nat              -- old age took a point of this ability
  | DiedOfAge String
  | GoneForGood String               -- old age took this member: no coming back
  | TimeFlows                        -- the room of time: a year for everyone
  | AgedByTouch String
  | Retired String String            -- the old member, the heir
  | NotOldEnough String
  | Rejuvenated String Nat           -- the age now
  | NoLevelToGive String             -- the spring of youth asks a level
  | GateShut
  | CogDoorShut
  | CogFitted
  | RiddleDoorShut
  | RiddleSolved
  | RiddleWrong
  | LeverPulled
  | PlatePressed
  | PlatesReset
  | PlatesDone
  | ShutIn
  | ReturnJammed
  | SlotStop (List Symbol) Nat       -- the reels, and what they paid
  | Dealt (List Card)
  | PokerShow (List Card) HandRank Nat  -- the hand after the draw, and what it paid
  | WheelStop Nat Nat                -- the pocket, and what the bet paid
  | RaidCome                         -- the watch bursts into the casino
  | Imprisoned Nat                   -- the gold taken on going to jail
  | FledTown                         -- out of Raul after fighting the watch
  | BannedGate Nat                   -- the days the ban still lasts
  | Drank String Nat Nat             -- the drinker, the cups down, the prize so far
  | Collapsed String Nat Bool        -- the drinker, at which cup, and whether it killed
  | DrinkPaid Nat                    -- the prize taken
  | Click String Nat                 -- an empty chamber: who, and the gold won
  | Shot String                      -- the bullet
  | ArenaBout Nat                    -- the round beginning
  | ArenaWon Nat Nat                 -- the round won, the purse
  | ArenaChampion Nat                -- all five won: the purse paid
  | ArenaLost                        -- carried out, the purse gone
  | ArenaLeft                        -- the purse given up
  | ArenaPaid Nat                    -- the purse taken between rounds
  | NotAllFit                        -- someone cannot fight
  | RoundWon                         -- an arena round won
  | PulledToday                      -- Russian roulette is played once a day
  | Closed Facility                  -- shut at this hour
  | PhaseTurned Phase                -- the sky changes: dawn, day, dusk or night
  | Critical String MonsterKind      -- a ninja's blow kills outright
  | ClassChanged String Class
  | CurseStruck String GearKind      -- the piece just put on is cursed
  | StuckCursed String GearKind      -- a cursed piece will not come off
  | Appraised GearKind
  | AppraiseFailed String
  | NoBishop
  | Uncursed String                  -- the temple broke the cursed gear
  | FellAsleep String
  | Silenced String
  | Petrified String
  | Unpetrified String
  | Drained String Nat               -- the level left
  | SleepMist MonsterKind
  | Gaze MonsterKind
  | DeadlyBlow MonsterKind
  | ColdBreath MonsterKind
  | Warped
  | FellThrough
  | InDarkness
  | MapRevealed
  | Chilled String Int
  | Wiped
  | Unlocked
  | LockedDoor
  | TrapAvoided String              -- the thief spots the trap
  | TrapSprung
  | TrapHurt String Int
  | Disarmed String                 -- the thief disarms a chest
  | NeedleHurt String Int            -- a chest trap hurts the opener
  | FoundGold Nat
  | FoundItem Item
  | NothingHere
  | Entered Place                    -- by stairs or an entrance
  | InTown
  | AtDoor Facility                  -- stepped up to a door in the town
  | NotHere Facility                 -- a facility's service away from its door
  | Lodged Room Nat                  -- the room and the price of the night
  | Treated String
  | NoTreatment String
  | Sold Item Nat
  | TookOff String GearKind
  | UsedAntidote String
  | NotPoisoned String
  | Recruited String
  | Joined String
  | LeftParty String
  | BadName
  | NameTaken String
  | TavernFull                       -- the party and the waiting room hold 12
  | PartyFull
  | LastMember                       -- leaving would leave nobody able to act
  | Camped Nat                       -- the day that has begun
  | PoisonAche String                -- poison worked through the night
  | Ambushed                         -- monsters came in the night
  | SealedDoor                       -- the seal holds without the orb
  | BarredDoor Bar                   -- only a party of these passes
  | GateBarred Burg                  -- the town lets in only men, or women
  | Bathed String Sex                -- the fountain changed this member into this sex
  | Unsealed                         -- the orb opens the seal
  | DragonRoars                      -- the dragon wakes in its lair
  | GuardianStands MonsterKind       -- a dungeon's guardian bars the way
  | SpringSealed                     -- the Spring's guardian sleeps until both fiends fall
  | SpringAwakens                    -- both fiends have fallen: the guardian wakes
  | NoFleeing                        -- there is no running from the dragon
  | Breath MonsterKind               -- fire over the front row
  | Burned String Int
  | FoeBolt MonsterKind String Int    -- a monster's spell hurts a member
  | Regenerated MonsterKind          -- trolls' wounds close
  | DragonSlain                      -- and its fang is taken
  | Raised String                    -- a dead member lives again
  | Resisted String                  -- luck turns poison or paralysis aside
  | Dodged String                    -- luck turns a trap aside
  | NotQualified Class               -- the abilities do not allow the class
  | Story Nat                        -- a line of the opening
  | QuestTaken Quest
  | QuestNotOffered Quest            -- taken already, or done
  | QuestsFull
  | QuestProgress Quest Nat          -- how far it has gone
  | QuestDone Quest Nat Nat          -- reported: gold, and experience each
  | NoQuestDone
  | AtPerson Person                  -- someone stands here
  | Talk Person Nat                  -- what they say, by how far the story has gone
  | WritingHere
  | Inscription Nat
  | HerbsHere                        -- herbs grow on this cell
  | PickedHerb
  | HerbsGone                        -- picked, not grown back yet
  | UsedHerb String Int
  | UsedPotion String Int
  | NoPotion
  | UsedItem String Item             -- who, what
  | ItemGone String Item             -- the last one was used before this member's turn
  | SpRestored String Nat
  | NoneLeft Item                    -- none in the inventory
  | Unneeded String Item             -- kept: the one it was for has fallen or is well
  | Weakened MonsterKind             -- the group's guard is broken
  | PartyHasted
  | PartyBlessed
  | Sanctified                       -- the sanctuary keeps monsters away
  | SanctuaryFaded
  | NoNeed
  | Revived String
  | CannotAfford String Nat
  | Triumphed
  | Bought Item
  | TooPoor Nat                       -- the price
  | Equipped String GearKind
  | CannotEquip String GearKind


public export
Show Note where
  show Bumped = "Bumped"
  show ThroughDoor = "ThroughDoor"
  show (Encounter gs) = "Encounter " ++ show gs
  show (Hit a k d) = "Hit " ++ a ++ " " ++ show k ++ " " ++ show d
  show (Miss a k) = "Miss " ++ a ++ " " ++ show k
  show (SpellCast a s) = "SpellCast " ++ a ++ " " ++ show s
  show (FoeHurt k d) = "FoeHurt " ++ show k ++ " " ++ show d
  show (Healed a d) = "Healed " ++ a ++ " " ++ show d
  show (Warded a w) = "Warded " ++ a ++ " " ++ show w
  show (PartyWarded w) = "PartyWarded " ++ show w
  show (Slept k n) = "Slept " ++ show k ++ " " ++ show n
  show (Poisoned a) = "Poisoned " ++ a
  show (Paralyzed a) = "Paralyzed " ++ a
  show (Cured a) = "Cured " ++ a
  show Returned = "Returned"
  show (Fizzled a) = "Fizzled " ++ a
  show (CannotCast a s) = "CannotCast " ++ a ++ " " ++ show s
  show (Slain k) = "Slain " ++ show k
  show (FoeHit k a d) = "FoeHit " ++ show k ++ " " ++ a ++ " " ++ show d
  show (FoeMiss k a) = "FoeMiss " ++ show k ++ " " ++ a
  show (Fallen a) = "Fallen " ++ a
  show Escaped = "Escaped"
  show NoEscape = "NoEscape"
  show (Victory x g) = "Victory " ++ show x ++ " " ++ show g
  show (LevelUp a l) = "LevelUp " ++ a ++ " " ++ show l
  show (Grew a n) = "Grew " ++ a ++ " " ++ show n
  show (Withered a n) = "Withered " ++ a ++ " " ++ show n
  show (DiedOfAge a) = "DiedOfAge " ++ a
  show (GoneForGood a) = "GoneForGood " ++ a
  show TimeFlows = "TimeFlows"
  show (AgedByTouch a) = "AgedByTouch " ++ a
  show (Retired a b) = "Retired " ++ a ++ " " ++ b
  show (NotOldEnough a) = "NotOldEnough " ++ a
  show (Rejuvenated a n) = "Rejuvenated " ++ a ++ " " ++ show n
  show (NoLevelToGive a) = "NoLevelToGive " ++ a
  show GateShut = "GateShut"
  show CogDoorShut = "CogDoorShut"
  show CogFitted = "CogFitted"
  show RiddleDoorShut = "RiddleDoorShut"
  show RiddleSolved = "RiddleSolved"
  show RiddleWrong = "RiddleWrong"
  show LeverPulled = "LeverPulled"
  show PlatePressed = "PlatePressed"
  show PlatesReset = "PlatesReset"
  show PlatesDone = "PlatesDone"
  show ShutIn = "ShutIn"
  show ReturnJammed = "ReturnJammed"
  show (SlotStop ss n) = "SlotStop " ++ show ss ++ " " ++ show n
  show (Dealt cs) = "Dealt " ++ show cs
  show (PokerShow cs r n) = "PokerShow " ++ show cs ++ " " ++ show r ++ " " ++ show n
  show (WheelStop k n) = "WheelStop " ++ show k ++ " " ++ show n
  show RaidCome = "RaidCome"
  show (Imprisoned n) = "Imprisoned " ++ show n
  show FledTown = "FledTown"
  show (BannedGate n) = "BannedGate " ++ show n
  show (Drank a k p) = "Drank " ++ a ++ " " ++ show k ++ " " ++ show p
  show (Collapsed a k d) = "Collapsed " ++ a ++ " " ++ show k ++ " " ++ show d
  show (DrinkPaid n) = "DrinkPaid " ++ show n
  show (Click a n) = "Click " ++ a ++ " " ++ show n
  show (Shot a) = "Shot " ++ a
  show (ArenaBout k) = "ArenaBout " ++ show k
  show (ArenaWon k p) = "ArenaWon " ++ show k ++ " " ++ show p
  show (ArenaChampion p) = "ArenaChampion " ++ show p
  show ArenaLost = "ArenaLost"
  show ArenaLeft = "ArenaLeft"
  show (ArenaPaid p) = "ArenaPaid " ++ show p
  show NotAllFit = "NotAllFit"
  show RoundWon = "RoundWon"
  show PulledToday = "PulledToday"
  show (Closed f) = "Closed " ++ show f
  show (PhaseTurned p) = "PhaseTurned " ++ show p
  show (Critical a k) = "Critical " ++ a ++ " " ++ show k
  show (ClassChanged a c) = "ClassChanged " ++ a ++ " " ++ show c
  show (CurseStruck a k) = "CurseStruck " ++ a ++ " " ++ show k
  show (StuckCursed a k) = "StuckCursed " ++ a ++ " " ++ show k
  show (Appraised k) = "Appraised " ++ show k
  show (AppraiseFailed a) = "AppraiseFailed " ++ a
  show NoBishop = "NoBishop"
  show (Uncursed a) = "Uncursed " ++ a
  show (FellAsleep a) = "FellAsleep " ++ a
  show (Silenced a) = "Silenced " ++ a
  show (Petrified a) = "Petrified " ++ a
  show (Unpetrified a) = "Unpetrified " ++ a
  show (Drained a l) = "Drained " ++ a ++ " " ++ show l
  show (SleepMist k) = "SleepMist " ++ show k
  show (Gaze k) = "Gaze " ++ show k
  show (DeadlyBlow k) = "DeadlyBlow " ++ show k
  show (ColdBreath k) = "ColdBreath " ++ show k
  show Warped = "Warped"
  show FellThrough = "FellThrough"
  show InDarkness = "InDarkness"
  show MapRevealed = "MapRevealed"
  show (Chilled a d) = "Chilled " ++ a ++ " " ++ show d
  show Wiped = "Wiped"
  show Unlocked = "Unlocked"
  show LockedDoor = "LockedDoor"
  show (TrapAvoided a) = "TrapAvoided " ++ a
  show TrapSprung = "TrapSprung"
  show (TrapHurt a d) = "TrapHurt " ++ a ++ " " ++ show d
  show (Disarmed a) = "Disarmed " ++ a
  show (NeedleHurt a d) = "NeedleHurt " ++ a ++ " " ++ show d
  show (FoundGold n) = "FoundGold " ++ show n
  show (FoundItem i) = "FoundItem " ++ show i
  show NothingHere = "NothingHere"
  show (Entered p) = "Entered " ++ show p
  show InTown = "InTown"
  show (AtDoor f) = "AtDoor " ++ show f
  show (NotHere f) = "NotHere " ++ show f
  show (Lodged r n) = "Lodged " ++ show r ++ " " ++ show n
  show (Treated a) = "Treated " ++ a
  show (NoTreatment a) = "NoTreatment " ++ a
  show (Sold i n) = "Sold " ++ show i ++ " " ++ show n
  show (TookOff a k) = "TookOff " ++ a ++ " " ++ show k
  show (UsedAntidote a) = "UsedAntidote " ++ a
  show (NotPoisoned a) = "NotPoisoned " ++ a
  show (Recruited a) = "Recruited " ++ a
  show (Joined a) = "Joined " ++ a
  show (LeftParty a) = "LeftParty " ++ a
  show BadName = "BadName"
  show (NameTaken a) = "NameTaken " ++ a
  show TavernFull = "TavernFull"
  show PartyFull = "PartyFull"
  show LastMember = "LastMember"
  show (Camped d) = "Camped " ++ show d
  show (PoisonAche a) = "PoisonAche " ++ a
  show Ambushed = "Ambushed"
  show SealedDoor = "SealedDoor"
  show (BarredDoor b) = "BarredDoor " ++ show b
  show (GateBarred b) = "GateBarred " ++ show b
  show (Bathed a x) = "Bathed " ++ a ++ " " ++ show x
  show Unsealed = "Unsealed"
  show DragonRoars = "DragonRoars"
  show (GuardianStands k) = "GuardianStands " ++ show k
  show SpringSealed = "SpringSealed"
  show SpringAwakens = "SpringAwakens"
  show NoFleeing = "NoFleeing"
  show (Breath k) = "Breath " ++ show k
  show (Burned a n) = "Burned " ++ a ++ " " ++ show n
  show (FoeBolt k a n) = "FoeBolt " ++ show k ++ " " ++ a ++ " " ++ show n
  show (Regenerated k) = "Regenerated " ++ show k
  show DragonSlain = "DragonSlain"
  show (Raised a) = "Raised " ++ a
  show (Resisted a) = "Resisted " ++ a
  show (Dodged a) = "Dodged " ++ a
  show (NotQualified c) = "NotQualified " ++ show c
  show (Story n) = "Story " ++ show n
  show (QuestTaken q) = "QuestTaken " ++ show q
  show (QuestNotOffered q) = "QuestNotOffered " ++ show q
  show QuestsFull = "QuestsFull"
  show (QuestProgress q n) = "QuestProgress " ++ show q ++ " " ++ show n
  show (QuestDone q g x) = "QuestDone " ++ show q ++ " " ++ show g ++ " " ++ show x
  show NoQuestDone = "NoQuestDone"
  show (AtPerson p) = "AtPerson " ++ show p
  show (Talk p n) = "Talk " ++ show p ++ " " ++ show n
  show WritingHere = "WritingHere"
  show (Inscription n) = "Inscription " ++ show n
  show HerbsHere = "HerbsHere"
  show PickedHerb = "PickedHerb"
  show HerbsGone = "HerbsGone"
  show (UsedHerb a d) = "UsedHerb " ++ a ++ " " ++ show d
  show (UsedPotion a d) = "UsedPotion " ++ a ++ " " ++ show d
  show NoPotion = "NoPotion"
  show (UsedItem a i) = "UsedItem " ++ a ++ " " ++ show i
  show (ItemGone a i) = "ItemGone " ++ a ++ " " ++ show i
  show (SpRestored a n) = "SpRestored " ++ a ++ " " ++ show n
  show (NoneLeft i) = "NoneLeft " ++ show i
  show (Unneeded a i) = "Unneeded " ++ a ++ " " ++ show i
  show (Weakened k) = "Weakened " ++ show k
  show PartyHasted = "PartyHasted"
  show PartyBlessed = "PartyBlessed"
  show Sanctified = "Sanctified"
  show SanctuaryFaded = "SanctuaryFaded"
  show NoNeed = "NoNeed"
  show (Revived a) = "Revived " ++ a
  show (CannotAfford a n) = "CannotAfford " ++ a ++ " " ++ show n
  show Triumphed = "Triumphed"
  show (Bought i) = "Bought " ++ show i
  show (TooPoor n) = "TooPoor " ++ show n
  show (Equipped a k) = "Equipped " ++ a ++ " " ++ show k
  show (CannotEquip a k) = "CannotEquip " ++ a ++ " " ++ show k

public export
Eq Note where
  Bumped == Bumped = True
  ThroughDoor == ThroughDoor = True
  Encounter gs == Encounter gs' = gs == gs'
  Hit a k d == Hit a' k' d' = a == a' && k == k' && d == d'
  Miss a k == Miss a' k' = a == a' && k == k'
  Slain k == Slain k' = k == k'
  FoeHit k a d == FoeHit k' a' d' = k == k' && a == a' && d == d'
  FoeMiss k a == FoeMiss k' a' = k == k' && a == a'
  Fallen a == Fallen a' = a == a'
  Escaped == Escaped = True
  NoEscape == NoEscape = True
  Victory x g == Victory x' g' = x == x' && g == g'
  LevelUp a l == LevelUp a' l' = a == a' && l == l'
  Wiped == Wiped = True
  a == b = show a == show b

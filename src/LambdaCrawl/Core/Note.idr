||| Things that happened, for the message log.  They carry names and
||| numbers; `App.Text` turns them into sentences, so the core stays free of
||| any language.
module LambdaCrawl.Core.Note

import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Gear

%default total

public export
data Note
  = Bumped
  | ThroughDoor
  | Encounter MonsterKind Nat         -- a group of this size appears
  | Hit String MonsterKind Int        -- member hits monster for damage
  | Miss String MonsterKind
  | Bolt String MonsterKind Int       -- a mage's bolt
  | Heal String String Int            -- priest heals member by amount
  | Slain MonsterKind
  | FoeHit MonsterKind String Int     -- monster hits member for damage
  | FoeMiss MonsterKind String
  | Fallen String                     -- a member dies
  | Escaped
  | NoEscape
  | Victory Nat Nat                   -- experience for each survivor, gold
  | LevelUp String Nat
  | Wiped
  | Rested
  | NoRestHere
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
  | Descended Nat                    -- now on this floor (0 = first)
  | Climbed Nat
  | AtEntrance
  | UsedPotion String Int
  | NoPotion
  | NoNeed
  | Revived String
  | CannotAfford String Nat
  | Triumphed
  | Bought Item
  | TooPoor Nat                       -- the price
  | ShopIsAtEntrance
  | Equipped String GearKind
  | CannotEquip String GearKind


public export
Show Note where
  show Bumped = "Bumped"
  show ThroughDoor = "ThroughDoor"
  show (Encounter k n) = "Encounter " ++ show k ++ " " ++ show n
  show (Hit a k d) = "Hit " ++ a ++ " " ++ show k ++ " " ++ show d
  show (Miss a k) = "Miss " ++ a ++ " " ++ show k
  show (Bolt a k d) = "Bolt " ++ a ++ " " ++ show k ++ " " ++ show d
  show (Heal a b d) = "Heal " ++ a ++ " " ++ b ++ " " ++ show d
  show (Slain k) = "Slain " ++ show k
  show (FoeHit k a d) = "FoeHit " ++ show k ++ " " ++ a ++ " " ++ show d
  show (FoeMiss k a) = "FoeMiss " ++ show k ++ " " ++ a
  show (Fallen a) = "Fallen " ++ a
  show Escaped = "Escaped"
  show NoEscape = "NoEscape"
  show (Victory x g) = "Victory " ++ show x ++ " " ++ show g
  show (LevelUp a l) = "LevelUp " ++ a ++ " " ++ show l
  show Wiped = "Wiped"
  show Rested = "Rested"
  show NoRestHere = "NoRestHere"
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
  show (Descended f) = "Descended " ++ show f
  show (Climbed f) = "Climbed " ++ show f
  show AtEntrance = "AtEntrance"
  show (UsedPotion a d) = "UsedPotion " ++ a ++ " " ++ show d
  show NoPotion = "NoPotion"
  show NoNeed = "NoNeed"
  show (Revived a) = "Revived " ++ a
  show (CannotAfford a n) = "CannotAfford " ++ a ++ " " ++ show n
  show Triumphed = "Triumphed"
  show (Bought i) = "Bought " ++ show i
  show (TooPoor n) = "TooPoor " ++ show n
  show ShopIsAtEntrance = "ShopIsAtEntrance"
  show (Equipped a k) = "Equipped " ++ a ++ " " ++ show k
  show (CannotEquip a k) = "CannotEquip " ++ a ++ " " ++ show k

public export
Eq Note where
  Bumped == Bumped = True
  ThroughDoor == ThroughDoor = True
  Encounter k n == Encounter k' n' = k == k' && n == n'
  Hit a k d == Hit a' k' d' = a == a' && k == k' && d == d'
  Miss a k == Miss a' k' = a == a' && k == k'
  Bolt a k d == Bolt a' k' d' = a == a' && k == k' && d == d'
  Heal a b d == Heal a' b' d' = a == a' && b == b' && d == d'
  Slain k == Slain k' = k == k'
  FoeHit k a d == FoeHit k' a' d' = k == k' && a == a' && d == d'
  FoeMiss k a == FoeMiss k' a' = k == k' && a == a'
  Fallen a == Fallen a' = a == a'
  Escaped == Escaped = True
  NoEscape == NoEscape = True
  Victory x g == Victory x' g' = x == x' && g == g'
  LevelUp a l == LevelUp a' l' = a == a' && l == l'
  Wiped == Wiped = True
  Rested == Rested = True
  NoRestHere == NoRestHere = True
  a == b = show a == show b

||| Things that happened, for the message log.  They carry names and
||| numbers; `App.Text` turns them into sentences, so the core stays free of
||| any language.
module LambdaCrawl.Core.Note

import LambdaCrawl.Core.Monster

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
  _ == _ = False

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

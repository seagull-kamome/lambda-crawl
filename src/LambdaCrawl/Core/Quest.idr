||| The tavern's quests: what each asks and pays.
module LambdaCrawl.Core.Quest

import LambdaCrawl.Core.Monster

%default total

public export
data Quest = RatHunt | BoneHunt | HerbGathering | LostCloak | DeepDescent | TrollHunt

public export
Eq Quest where
  RatHunt == RatHunt = True
  BoneHunt == BoneHunt = True
  HerbGathering == HerbGathering = True
  LostCloak == LostCloak = True
  DeepDescent == DeepDescent = True
  TrollHunt == TrollHunt = True
  _ == _ = False

public export
Show Quest where
  show RatHunt = "RatHunt"
  show BoneHunt = "BoneHunt"
  show HerbGathering = "HerbGathering"
  show LostCloak = "LostCloak"
  show DeepDescent = "DeepDescent"
  show TrollHunt = "TrollHunt"

||| Every quest, in the order the board lists them.
export
allQuests : List Quest
allQuests = [RatHunt, BoneHunt, HerbGathering, LostCloak, DeepDescent, TrollHunt]

||| How many quests can be taken at once.
export
questLimit : Nat
questLimit = 3

||| How far a quest must go: monsters slain, cloaks brought or floors reached.
export
questGoal : Quest -> Nat
questGoal RatHunt = 10
questGoal BoneHunt = 8
questGoal HerbGathering = 3
questGoal LostCloak = 1
questGoal DeepDescent = 1
questGoal TrollHunt = 3

||| The cheap quests come back to the board some days after they are
||| reported; the others are done once.
export
repeatable : Quest -> Bool
repeatable RatHunt = True
repeatable BoneHunt = True
repeatable HerbGathering = True
repeatable _ = False

||| The days before a repeatable quest is offered again.
export
questCooldown : Nat
questCooldown = 7

||| The days before picked herbs grow back.
export
regrowDays : Nat
regrowDays = 2

||| The monster a hunt counts.
export
quarry : Quest -> Maybe MonsterKind
quarry RatHunt = Just GiantRat
quarry BoneHunt = Just Skeleton
quarry TrollHunt = Just Troll
quarry _ = Nothing

||| The gold, and the experience for each living member.
export
questPay : Quest -> (Nat, Nat)
questPay RatHunt = (100, 60)
questPay BoneHunt = (200, 150)
questPay HerbGathering = (60, 30)
questPay LostCloak = (250, 100)
questPay DeepDescent = (300, 400)
questPay TrollHunt = (500, 600)

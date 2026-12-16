||| The tavern's quests: what each asks and pays.
module LambdaCrawl.Core.Quest

import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Monster

%default total

public export
data Quest = RatHunt | BoneHunt | HerbGathering | LostCloak | DeepDescent | TrollHunt
  -- deliveries
  | GoodsToMare | BlanketsToNord | ElderLetter | FishToLinden
  | SaltToKarst | FisherNews | SpiceToLinden | FruitToKarst
  | StarChart | FursToLinden | HunterMedicine | OreToSahal
  | MithrilSample | WineToSelene | SilkToGarm
  | AutomatonHunt

public export
Eq Quest where
  RatHunt == RatHunt = True
  BoneHunt == BoneHunt = True
  HerbGathering == HerbGathering = True
  LostCloak == LostCloak = True
  DeepDescent == DeepDescent = True
  TrollHunt == TrollHunt = True
  AutomatonHunt == AutomatonHunt = True
  GoodsToMare == GoodsToMare = True
  BlanketsToNord == BlanketsToNord = True
  ElderLetter == ElderLetter = True
  FishToLinden == FishToLinden = True
  SaltToKarst == SaltToKarst = True
  FisherNews == FisherNews = True
  SpiceToLinden == SpiceToLinden = True
  FruitToKarst == FruitToKarst = True
  StarChart == StarChart = True
  FursToLinden == FursToLinden = True
  HunterMedicine == HunterMedicine = True
  OreToSahal == OreToSahal = True
  MithrilSample == MithrilSample = True
  WineToSelene == WineToSelene = True
  SilkToGarm == SilkToGarm = True
  _ == _ = False

public export
Show Quest where
  show RatHunt = "RatHunt"
  show BoneHunt = "BoneHunt"
  show HerbGathering = "HerbGathering"
  show LostCloak = "LostCloak"
  show DeepDescent = "DeepDescent"
  show TrollHunt = "TrollHunt"
  show AutomatonHunt = "AutomatonHunt"
  show GoodsToMare = "GoodsToMare"
  show BlanketsToNord = "BlanketsToNord"
  show ElderLetter = "ElderLetter"
  show FishToLinden = "FishToLinden"
  show SaltToKarst = "SaltToKarst"
  show FisherNews = "FisherNews"
  show SpiceToLinden = "SpiceToLinden"
  show FruitToKarst = "FruitToKarst"
  show StarChart = "StarChart"
  show FursToLinden = "FursToLinden"
  show HunterMedicine = "HunterMedicine"
  show OreToSahal = "OreToSahal"
  show MithrilSample = "MithrilSample"
  show WineToSelene = "WineToSelene"
  show SilkToGarm = "SilkToGarm"

||| Every quest, in the order the board lists them.
export
allQuests : List Quest
allQuests = [RatHunt, BoneHunt, HerbGathering, LostCloak, DeepDescent, TrollHunt
            , GoodsToMare, BlanketsToNord, ElderLetter, FishToLinden, SaltToKarst, FisherNews, SpiceToLinden, FruitToKarst, StarChart, FursToLinden, HunterMedicine, OreToSahal, MithrilSample, WineToSelene, SilkToGarm, AutomatonHunt]

||| How many quests can be taken at once.
export
questLimit : Nat
questLimit = 5

||| How far a quest must go: monsters slain, cloaks brought or floors reached.
export
questGoal : Quest -> Nat
questGoal RatHunt = 10
questGoal BoneHunt = 8
questGoal HerbGathering = 3
questGoal LostCloak = 1
questGoal DeepDescent = 1
questGoal TrollHunt = 3
questGoal AutomatonHunt = 4
questGoal _ = 1

||| The cheap quests come back to the board some days after they are
||| reported; the others are done once.
export
repeatable : Quest -> Bool
repeatable RatHunt = True
repeatable BoneHunt = True
repeatable HerbGathering = True
repeatable GoodsToMare = True
repeatable BlanketsToNord = True
repeatable FishToLinden = True
repeatable SaltToKarst = True
repeatable WineToSelene = True
repeatable SilkToGarm = True
repeatable SpiceToLinden = True
repeatable FruitToKarst = True
repeatable FursToLinden = True
repeatable OreToSahal = True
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
quarry AutomatonHunt = Just Automaton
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
questPay AutomatonHunt = (900, 900)
questPay GoodsToMare = (150, 80)
questPay BlanketsToNord = (250, 150)
questPay ElderLetter = (600, 400)
questPay FishToLinden = (150, 80)
questPay SaltToKarst = (300, 200)
questPay FisherNews = (500, 300)
questPay SpiceToLinden = (200, 120)
questPay FruitToKarst = (300, 200)
questPay StarChart = (700, 500)
questPay FursToLinden = (250, 150)
questPay HunterMedicine = (600, 400)
questPay OreToSahal = (300, 200)
questPay MithrilSample = (800, 600)
questPay WineToSelene = (400, 250)
questPay SilkToGarm = (400, 250)

||| The town whose tavern offers a quest.
export
questFrom : Quest -> Burg
questFrom GoodsToMare = Linden
questFrom BlanketsToNord = Linden
questFrom ElderLetter = Linden
questFrom FishToLinden = Mare
questFrom SaltToKarst = Mare
questFrom FisherNews = Mare
questFrom SpiceToLinden = Sahal
questFrom FruitToKarst = Sahal
questFrom StarChart = Sahal
questFrom FursToLinden = Nord
questFrom HunterMedicine = Nord
questFrom OreToSahal = Karst
questFrom MithrilSample = Karst
questFrom AutomatonHunt = Karst
questFrom WineToSelene = Garm
questFrom SilkToGarm = Selene
questFrom _ = Linden

||| Where a delivery goes: it is done on reaching that town's tavern.
export
deliverTo : Quest -> Maybe Burg
deliverTo GoodsToMare = Just Mare
deliverTo BlanketsToNord = Just Nord
deliverTo ElderLetter = Just Karst
deliverTo FishToLinden = Just Linden
deliverTo SaltToKarst = Just Karst
deliverTo FisherNews = Just Nord
deliverTo SpiceToLinden = Just Linden
deliverTo FruitToKarst = Just Karst
deliverTo StarChart = Just Nord
deliverTo FursToLinden = Just Linden
deliverTo HunterMedicine = Just Sahal
deliverTo OreToSahal = Just Sahal
deliverTo MithrilSample = Just Mare
deliverTo WineToSelene = Just Selene
deliverTo SilkToGarm = Just Garm
deliverTo _ = Nothing

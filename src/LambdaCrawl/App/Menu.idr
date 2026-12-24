||| The menus of the app: the town's facilities, the inventory and spell
||| casting.
|||
||| A menu only collects choices; when the last choice is made, `pick`
||| hands a complete `Command` to the core, which checks it again.  This
||| module is pure, so the menu flow can be tested.
module LambdaCrawl.App.Menu

import Data.List
import Data.Maybe
import Data.String
import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Casino
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Party
import LambdaCrawl.Core.Spell

%default total

public export
data Menu
  = NoMenu
  | InnMenu
  | ShopMenu              -- buy or sell
  | BuyMenu
  | SellMenu
  | AppraiseMenu          -- the shop identifies gear
  | BishopMenu            -- a bishop identifies gear, from the camp
  | TempleMenu
  | ItemMenu
  | ItemTarget Item       -- whom to give the potion or the gear
  | CasterMenu            -- exploring: who casts
  | SpellMenu Nat         -- the spells of this member
  | SpellTarget Nat Spell -- the ally this member's spell is aimed at
  | FoeTarget Nat (Maybe Spell) -- the group this member fights or casts at
  | BattleItems Nat       -- the items this member may use in battle
  | ItemAlly Nat Item     -- whom this member uses the item on
  | ItemFoe Nat Item      -- the group this member throws the item at
  | TavernMenu
  | RaceMenu              -- the race of a new character
  | StatsMenu Race Abilities  -- spending the bonus points
  | ClassMenu Race Abilities  -- the class of a new character
  | SexMenu Race Abilities Class  -- the sex of a new character
  | NameEntry Race Abilities Class Sex String  -- typing the new character's name
  | JoinMenu              -- who waiting joins the party
  | LeaveMenu             -- which member goes to wait
  | OrderMenu Bool (Maybe Nat)  -- the marching order, from the tavern or not, and the member to move
  | ChangeWho             -- which member changes class
  | ChangeTo Nat          -- the class this member takes up
  | History Nat           -- the messages, this many back from the newest
  | HelpMenu
  | FountainMenu          -- who steps into the fountain of the Spring
  | YouthMenu             -- who drinks from the spring of youth
  | RiddleMenu Nat        -- the answers to this riddle
  | CasinoMenu            -- which game
  | DenMenu               -- which game below
  | DrinkWho              -- who drinks
  | DrinkMenu Nat         -- another cup for this member, or stop
  | ArenaMenu             -- enter, fight on, or take the purse
  | TriggerWho            -- who pulls the trigger
  | TriggerStake Nat      -- for how much
  | SlotMenu              -- the stake for a spin
  | PokerBet              -- the stake for a hand
  | PokerHold (List Bool) -- which cards to keep
  | RouletteBet           -- the stake on the wheel
  | RouletteKind Nat      -- what the stake goes on
  | RouletteNumber Nat String  -- typing the one number
  | RetireWho             -- which member retires
  | HeirClass Nat         -- the class of this member's heir
  | HeirSex Nat Class     -- the sex of the heir
  | HeirName Nat Class Sex String  -- typing the heir's name
  | DetailPick            -- whose details to show
  | Detail Nat            -- the details of this member
  | CampMenu              -- items, spells, members, quests and sleep, outside battle
  | QuestBoard            -- the tavern's quests
  | QuestLog              -- the quests taken and done, from the camp
  | BookMenu              -- the monster book and the tallies, from the camp
  | BookMore              -- the monster book's second page
  | BookPage Nat          -- one kind of `allMonsters`
  | GearPick Nat Slot     -- what this member puts in the slot, or takes off
  | OptionsMenu

public export
Eq Menu where
  NoMenu == NoMenu = True
  InnMenu == InnMenu = True
  ShopMenu == ShopMenu = True
  BuyMenu == BuyMenu = True
  SellMenu == SellMenu = True
  AppraiseMenu == AppraiseMenu = True
  BishopMenu == BishopMenu = True
  TempleMenu == TempleMenu = True
  ItemMenu == ItemMenu = True
  ItemTarget a == ItemTarget b = a == b
  CasterMenu == CasterMenu = True
  SpellMenu a == SpellMenu b = a == b
  SpellTarget a s == SpellTarget b t = a == b && s == t
  FoeTarget a s == FoeTarget b t = a == b && s == t
  BattleItems a == BattleItems b = a == b
  ItemAlly a i == ItemAlly b j = a == b && i == j
  ItemFoe a i == ItemFoe b j = a == b && i == j
  TavernMenu == TavernMenu = True
  RaceMenu == RaceMenu = True
  StatsMenu r a == StatsMenu q b = r == q && a == b
  ClassMenu r a == ClassMenu q b = r == q && a == b
  SexMenu r a c == SexMenu q b d = r == q && a == b && c == d
  NameEntry r a c x s == NameEntry q b d y t = r == q && a == b && c == d && x == y && s == t
  JoinMenu == JoinMenu = True
  LeaveMenu == LeaveMenu = True
  OrderMenu a i == OrderMenu b j = a == b && i == j
  ChangeWho == ChangeWho = True
  ChangeTo a == ChangeTo b = a == b
  History a == History b = a == b
  HelpMenu == HelpMenu = True
  FountainMenu == FountainMenu = True
  YouthMenu == YouthMenu = True
  RiddleMenu a == RiddleMenu b = a == b
  CasinoMenu == CasinoMenu = True
  DenMenu == DenMenu = True
  DrinkWho == DrinkWho = True
  DrinkMenu a == DrinkMenu b = a == b
  ArenaMenu == ArenaMenu = True
  TriggerWho == TriggerWho = True
  TriggerStake a == TriggerStake b = a == b
  SlotMenu == SlotMenu = True
  PokerBet == PokerBet = True
  PokerHold a == PokerHold b = a == b
  RouletteBet == RouletteBet = True
  RouletteKind a == RouletteKind b = a == b
  RouletteNumber a s == RouletteNumber b t = a == b && s == t
  RetireWho == RetireWho = True
  HeirClass a == HeirClass b = a == b
  HeirSex a k == HeirSex b j = a == b && k == j
  HeirName a k x s == HeirName b j y t = a == b && k == j && x == y && s == t
  DetailPick == DetailPick = True
  Detail a == Detail b = a == b
  CampMenu == CampMenu = True
  QuestBoard == QuestBoard = True
  QuestLog == QuestLog = True
  BookMenu == BookMenu = True
  BookMore == BookMore = True
  BookPage a == BookPage b = a == b
  GearPick a w == GearPick b v = a == b && w == v
  OptionsMenu == OptionsMenu = True
  _ == _ = False

public export
Show Menu where
  show NoMenu = "NoMenu"
  show InnMenu = "InnMenu"
  show ShopMenu = "ShopMenu"
  show BuyMenu = "BuyMenu"
  show SellMenu = "SellMenu"
  show AppraiseMenu = "AppraiseMenu"
  show BishopMenu = "BishopMenu"
  show TempleMenu = "TempleMenu"
  show ItemMenu = "ItemMenu"
  show (ItemTarget i) = "ItemTarget " ++ show i
  show CasterMenu = "CasterMenu"
  show (SpellMenu i) = "SpellMenu " ++ show i
  show (SpellTarget i s) = "SpellTarget " ++ show i ++ " " ++ show s
  show (FoeTarget i s) = "FoeTarget " ++ show i ++ " " ++ show s
  show (BattleItems i) = "BattleItems " ++ show i
  show (ItemAlly i it) = "ItemAlly " ++ show i ++ " " ++ show it
  show (ItemFoe i it) = "ItemFoe " ++ show i ++ " " ++ show it
  show TavernMenu = "TavernMenu"
  show RaceMenu = "RaceMenu"
  show (StatsMenu r a) = "StatsMenu " ++ show r ++ " " ++ show a
  show (ClassMenu r a) = "ClassMenu " ++ show r ++ " " ++ show a
  show (SexMenu r a c) = "SexMenu " ++ show r ++ " " ++ show a ++ " " ++ show c
  show (NameEntry r a c x s) = "NameEntry " ++ show r ++ " " ++ show a ++ " " ++ show c ++ " " ++ show x ++ " " ++ show s
  show JoinMenu = "JoinMenu"
  show LeaveMenu = "LeaveMenu"
  show (OrderMenu a i) = "OrderMenu " ++ show a ++ " " ++ show i
  show ChangeWho = "ChangeWho"
  show (ChangeTo i) = "ChangeTo " ++ show i
  show (History n) = "History " ++ show n
  show HelpMenu = "HelpMenu"
  show FountainMenu = "FountainMenu"
  show YouthMenu = "YouthMenu"
  show (RiddleMenu r) = "RiddleMenu " ++ show r
  show CasinoMenu = "CasinoMenu"
  show DenMenu = "DenMenu"
  show DrinkWho = "DrinkWho"
  show (DrinkMenu i) = "DrinkMenu " ++ show i
  show ArenaMenu = "ArenaMenu"
  show TriggerWho = "TriggerWho"
  show (TriggerStake i) = "TriggerStake " ++ show i
  show SlotMenu = "SlotMenu"
  show PokerBet = "PokerBet"
  show (PokerHold hs) = "PokerHold " ++ show hs
  show RouletteBet = "RouletteBet"
  show (RouletteKind n) = "RouletteKind " ++ show n
  show (RouletteNumber n s) = "RouletteNumber " ++ show n ++ " " ++ show s
  show RetireWho = "RetireWho"
  show (HeirClass i) = "HeirClass " ++ show i
  show (HeirSex i k) = "HeirSex " ++ show i ++ " " ++ show k
  show (HeirName i k x s) = "HeirName " ++ show i ++ " " ++ show k ++ " " ++ show x ++ " " ++ show s
  show DetailPick = "DetailPick"
  show (Detail i) = "Detail " ++ show i
  show CampMenu = "CampMenu"
  show QuestBoard = "QuestBoard"
  show QuestLog = "QuestLog"
  show BookMenu = "BookMenu"
  show BookMore = "BookMore"
  show (BookPage n) = "BookPage " ++ show n
  show (GearPick i s) = "GearPick " ++ show i ++ " " ++ show s
  show OptionsMenu = "OptionsMenu"

||| What a choice in a menu does: a command for the core, or a change of
||| the settings, which the core knows nothing about.
public export
data Action = Core Command | ToggleLang | ToggleColor

public export
Eq Action where
  Core a == Core b = a == b
  ToggleLang == ToggleLang = True
  ToggleColor == ToggleColor = True
  _ == _ = False

public export
Show Action where
  show (Core c) = "Core (" ++ show c ++ ")"
  show ToggleLang = "ToggleLang"
  show ToggleColor = "ToggleColor"

||| The inventory grouped by item, in the order first acquired.
export
stacks : List Item -> List (Item, Nat)
stacks = foldl add []
  where
    add : List (Item, Nat) -> Item -> List (Item, Nat)
    add [] i = [(i, 1)]
    add ((j, n) :: rest) i = if i == j then (j, S n) :: rest else (j, n) :: add rest i

fighting : Game -> Bool
fighting g = case g.mode of
  Fighting _ => True
  _ => False

||| The spells member `i` may choose from now: the known ones usable in
||| battle or outside it, whichever this is.
export
spellsFor : Game -> Nat -> List Spell
spellsFor g i =
  case memberAt i g.party of
    Nothing => []
    Just c => let known = if fighting g && c.silenced then [] else spellsOf c
              in filter (if fighting g then battleSpell else outsideBattle) known

||| The groups still standing, numbered from 0 on the screen in this order.
export
groupsStanding : Game -> List Nat
groupsStanding g = maybe [] (\b => livingGroups b.groups) (inBattle g)

||| Fighting goes straight at the only group standing, or asks which.
export
fightChoice : Game -> Nat -> Either Menu Command
fightChoice g i =
  case groupsStanding g of
    [] => Right (Give (Fight 0))
    [j] => Right (Give (Fight j))
    _ => Left (FoeTarget i Nothing)

||| Outside battle the menus belong to the camp: casting goes back to it.
camping : Game -> Bool
camping g = case g.mode of
  Exploring => True
  _ => False

afterCast : Game -> Menu
afterCast g = if camping g then CampMenu else NoMenu

||| The kinds of item the party has that can be used in battle, in the
||| order first acquired.
export
battleStock : Game -> List Item
battleStock g = nub (filter battleItem g.inventory)

||| The gear in the inventory a member could change to, one entry per kind:
||| weapons, or armour.
export
gearChoices : Game -> Slot -> List Item
gearChoices g w = nub (filter (\i => maybe False (\k => slotOf k == w) (gearOf i)) g.inventory)

||| Whom a spell aimed at one member can touch: the dead for the raising,
||| the living otherwise.
export
fitTarget : Spell -> Character -> Bool
fitTarget Raise c = not (alive c)
fitTarget StoneCure c = alive c && c.stoned
fitTarget _ c = alive c

||| The bonus points not yet spent.
export
pointsLeft : Game -> Race -> Abilities -> Int
pointsLeft g r a = cast g.bonus - spent r a

castCommand : Game -> Nat -> Spell -> Maybe Nat -> Action
castCommand g i s t = Core (if fighting g then Give (Cast s t) else CastOutside i s t)

||| The kinds on the monster book's first page; the rest are on the second.
export
bookPageSize : Nat
bookPageSize = 22

||| choose entry `n` (0-based) of the menu: maybe an action,
||| and the menu to show next.
export
pick : Game -> Menu -> Nat -> (Maybe Action, Menu)
pick g NoMenu _ = (Nothing, NoMenu)
pick g InnMenu n =
  case getAt n allRooms of
    Just r => (Just (Core (Lodge r)), NoMenu)
    Nothing => (Nothing, InnMenu)
pick g ShopMenu 0 = (Nothing, BuyMenu)
pick g ShopMenu 1 = (Nothing, SellMenu)
pick g ShopMenu 2 = (Nothing, AppraiseMenu)
pick g AppraiseMenu n = (Just (Core (Appraise n)), AppraiseMenu)
pick g BishopMenu n = (Just (Core (BishopAppraise n)), BishopMenu)
pick g ShopMenu _ = (Nothing, ShopMenu)
pick g BuyMenu n = (Just (Core (Buy n)), BuyMenu)
pick g SellMenu n = (Just (Core (Sell n)), SellMenu)
pick g TempleMenu n = (Just (Core (Care n)), TempleMenu)
pick g CampMenu 0 = (Nothing, ItemMenu)
pick g CampMenu 1 = (Nothing, CasterMenu)
pick g CampMenu 2 = (Nothing, DetailPick)
pick g CampMenu 3 = (Nothing, OrderMenu False Nothing)
pick g CampMenu 4 = (Nothing, QuestLog)
pick g CampMenu 5 = (Nothing, BookMenu)
pick g CampMenu 6 = (Just (Core Bivouac), CampMenu)
pick g CampMenu 7 = (Nothing, BishopMenu)
pick g CampMenu 8 = (Nothing, NoMenu)
pick g BookMenu n =
  if n == bookPageSize then (Nothing, BookMore) else
  case getAt n (take bookPageSize allMonsters) of
    Just k => (Nothing, if fst (seenOf k g.bestiary) > 0 then BookPage n else BookMenu)
    Nothing => (Nothing, BookMenu)
pick g BookMore n =
  if n == (length allMonsters `minus` bookPageSize) then (Nothing, BookMenu) else
  case getAt (bookPageSize + n) allMonsters of
    Just k => (Nothing, if fst (seenOf k g.bestiary) > 0 then BookPage (bookPageSize + n) else BookMore)
    Nothing => (Nothing, BookMore)
pick g (BookPage n) _ = (Nothing, BookPage n)
pick g QuestLog _ = (Nothing, QuestLog)
pick g CampMenu _ = (Nothing, CampMenu)
pick g ItemMenu n =
  case memberAt n (stacks g.inventory) of
    Just (Potion, _) => (Nothing, ItemTarget Potion)
    Just (Antidote, _) => (Nothing, ItemTarget Antidote)
    Just (Herb, _) => (Nothing, ItemTarget Herb)
    Just (ManaPotion, _) => (Nothing, ItemTarget ManaPotion)
    Just (Restorative, _) => (Nothing, ItemTarget Restorative)
    Just (Elixir, _) => (Nothing, ItemTarget Elixir)
    Just (GoldNeedle, _) => (Nothing, ItemTarget GoldNeedle)
    Just (YouthPotion, _) => (Nothing, ItemTarget YouthPotion)
    Just (ReturnScroll, _) => (Just (Core ReadScroll), NoMenu)
    Just (MapScroll, _) => (Just (Core ReadMap), NoMenu)
    _ => (Nothing, ItemMenu)
pick g (ItemTarget Potion) n = (Just (Core (PotionOn n)), ItemMenu)
pick g (ItemTarget Antidote) n = (Just (Core (AntidoteOn n)), ItemMenu)
pick g (ItemTarget Herb) n = (Just (Core (HerbOn n)), ItemMenu)
pick g (ItemTarget ManaPotion) n = (Just (Core (UseOn ManaPotion n)), ItemMenu)
pick g (ItemTarget Restorative) n = (Just (Core (UseOn Restorative n)), ItemMenu)
pick g (ItemTarget Elixir) n = (Just (Core (UseOn Elixir n)), ItemMenu)
pick g (ItemTarget GoldNeedle) n = (Just (Core (UseOn GoldNeedle n)), ItemMenu)
pick g (ItemTarget YouthPotion) n = (Just (Core (UseOn YouthPotion n)), ItemMenu)
pick g (ItemTarget _) _ = (Nothing, ItemMenu)
pick g CasterMenu n =
  if not (maybe False canAct (memberAt n g.party)) || null (spellsFor g n) then (Nothing, CasterMenu) else (Nothing, SpellMenu n)
pick g (SpellMenu i) n =
  case memberAt n (spellsFor g i) of
    Nothing => (Nothing, SpellMenu i)
    Just s => if maybe True (\c => c.sp < spellCost s) (memberAt i g.party) then (Nothing, SpellMenu i) else
              if aim s == OneAlly then (Nothing, SpellTarget i s) else
              if aim s == OneFoe && length (groupsStanding g) > 1 then (Nothing, FoeTarget i (Just s)) else
              (Just (castCommand g i s Nothing), afterCast g)
pick g (SpellTarget i s) n =
  if maybe False (fitTarget s) (memberAt n g.party)
     then (Just (castCommand g i s (Just n)), afterCast g)
     else (Nothing, SpellTarget i s)
pick g (FoeTarget i s) n =
  case getAt n (groupsStanding g) of
    Nothing => (Nothing, FoeTarget i s)
    Just j => (Just (Core (Give (maybe (Fight j) (\sp => Cast sp (Just j)) s))), NoMenu)
pick g (BattleItems i) n =
  case getAt n (battleStock g) of
    Nothing => (Nothing, BattleItems i)
    Just it => case itemAim it of
                 OneAlly => (Nothing, ItemAlly i it)
                 OneFoe => if length (groupsStanding g) > 1 then (Nothing, ItemFoe i it)
                           else (Just (Core (Give (UseItem it Nothing))), NoMenu)
                 _ => (Just (Core (Give (UseItem it Nothing))), NoMenu)
pick g (ItemAlly i it) n =
  if maybe False alive (memberAt n g.party) then (Just (Core (Give (UseItem it (Just n)))), NoMenu)
  else (Nothing, ItemAlly i it)
pick g (ItemFoe i it) n =
  case getAt n (groupsStanding g) of
    Just j => (Just (Core (Give (UseItem it (Just j)))), NoMenu)
    Nothing => (Nothing, ItemFoe i it)
pick g TavernMenu 0 = (Nothing, RaceMenu)
pick g TavernMenu 1 = (Nothing, JoinMenu)
pick g TavernMenu 2 = (Nothing, LeaveMenu)
pick g TavernMenu 3 = (Nothing, OrderMenu True Nothing)
pick g TavernMenu 4 = (Nothing, QuestBoard)
pick g TavernMenu 5 = (Just (Core ReportQuests), TavernMenu)
pick g TavernMenu 6 = (Nothing, ChangeWho)
pick g TavernMenu 7 = (Nothing, RetireWho)
pick g QuestBoard n =
  case getAt n (boardOf g) of
    Just q => (Just (Core (TakeQuest q)), QuestBoard)
    Nothing => (Nothing, QuestBoard)
pick g TavernMenu _ = (Nothing, TavernMenu)
pick g RaceMenu n =
  case getAt n allRaces of
    Just r => (Just (Core RollBonus), StatsMenu r (raceBase r))
    Nothing => (Nothing, RaceMenu)
pick g (StatsMenu r a) n =
  let left = pointsLeft g r a in
  case n of
    6 => (Nothing, StatsMenu r (raceBase r))
    7 => (Just (Core RollBonus), StatsMenu r (raceBase r))
    8 => (Nothing, if left == 0 then ClassMenu r a else StatsMenu r a)
    _ => (Nothing, if n < 6 && left > 0 then StatsMenu r (raise n a) else StatsMenu r a)
pick g (ClassMenu r a) n =
  case getAt n allClasses of
    Just c => (Nothing, if qualifies c a then SexMenu r a c else ClassMenu r a)
    Nothing => (Nothing, ClassMenu r a)
pick g (SexMenu r a c) 0 = (Nothing, NameEntry r a c Male "")
pick g (SexMenu r a c) 1 = (Nothing, NameEntry r a c Female "")
pick g (SexMenu r a c) _ = (Nothing, SexMenu r a c)
pick g (NameEntry r a c x s) _ = (Just (Core (Recruit x (trim s) r a c)), TavernMenu)
pick g JoinMenu n = (Just (Core (Join n)), JoinMenu)
pick g LeaveMenu n = (Just (Core (Leave n)), LeaveMenu)
pick g (OrderMenu t Nothing) n = (Nothing, OrderMenu t (if n < length g.party then Just n else Nothing))
pick g (OrderMenu t (Just i)) n =
  if n == i || n >= length g.party then (Nothing, OrderMenu t Nothing)
  else (Just (Core (Swap i n)), OrderMenu t Nothing)
pick g ChangeWho n = (Nothing, if n < length g.party then ChangeTo n else ChangeWho)
pick g (ChangeTo i) n =
  case getAt n allClasses of
    Just k => (Just (Core (ChangeClass i k)), ChangeWho)
    Nothing => (Nothing, ChangeTo i)
pick g (History n) _ = (Nothing, History n)
pick g HelpMenu _ = (Nothing, HelpMenu)
pick g FountainMenu n = if n < length g.party then (Just (Core (Bathe n)), FountainMenu) else (Nothing, FountainMenu)
pick g CasinoMenu 0 = (Nothing, SlotMenu)
pick g CasinoMenu 1 = (Nothing, if null g.hand then PokerBet else PokerHold (replicate 5 False))
pick g CasinoMenu 2 = (Nothing, RouletteBet)
pick g CasinoMenu _ = (Nothing, CasinoMenu)
pick g SlotMenu n = (map (Core . Spin) (getAt n stakes), SlotMenu)
pick g PokerBet n =
  case getAt n stakes of
    Just s => if s <= g.gold then (Just (Core (Deal s)), PokerHold (replicate 5 False)) else (Nothing, PokerBet)
    Nothing => (Nothing, PokerBet)
pick g (PokerHold hs) 5 = (Just (Core (Draw hs)), PokerBet)
pick g (PokerHold hs) n = (Nothing, PokerHold (if n < 5 then updateAt n not hs else hs))
pick g RouletteBet n = (Nothing, maybe RouletteBet RouletteKind (getAt n stakes))
pick g (RouletteKind s) 0 = (Just (Core (Wheel s OnRed)), RouletteKind s)
pick g (RouletteKind s) 1 = (Just (Core (Wheel s OnBlack)), RouletteKind s)
pick g (RouletteKind s) 2 = (Just (Core (Wheel s OnOdd)), RouletteKind s)
pick g (RouletteKind s) 3 = (Just (Core (Wheel s OnEven)), RouletteKind s)
pick g (RouletteKind s) 4 = (Nothing, RouletteNumber s "")
pick g (RouletteKind s) _ = (Nothing, RouletteKind s)
pick g (RouletteNumber s t) _ =
  case (unpack t, the Nat (cast t)) of
    ([], _) => (Nothing, RouletteNumber s t)
    (_, k) => if k <= 36 then (Just (Core (Wheel s (OnNumber k))), RouletteKind s) else (Nothing, RouletteNumber s t)
pick g DenMenu 0 = (Nothing, maybe DrinkWho (DrinkMenu . fst) g.bout)
pick g DenMenu 1 = (Nothing, ArenaMenu)
pick g DenMenu 2 = (Nothing, TriggerWho)
pick g DenMenu _ = (Nothing, DenMenu)
pick g DrinkWho n = if n < length g.party then (Just (Core (Drink n)), DrinkMenu n) else (Nothing, DrinkWho)
pick g (DrinkMenu i) 0 = (Just (Core (Drink i)), DrinkMenu i)
pick g (DrinkMenu i) 1 = (if isJust g.bout then Just (Core StopDrinking) else Nothing, DrinkMenu i)
pick g (DrinkMenu i) _ = (Nothing, DrinkMenu i)
pick g ArenaMenu 0 = (Just (Core (if g.arena == 0 then ArenaEnter else ArenaNext)), ArenaMenu)
pick g ArenaMenu 1 = (if g.arena > 0 then Just (Core ArenaQuit) else Nothing, ArenaMenu)
pick g ArenaMenu _ = (Nothing, ArenaMenu)
pick g TriggerWho n = if n < length g.party then (Nothing, TriggerStake n) else (Nothing, TriggerWho)
pick g (TriggerStake i) n = (map (\s => Core (Trigger i s)) (getAt n stakes), TriggerStake i)
pick g (RiddleMenu r) n = if n < 4 then (Just (Core (Answer n)), NoMenu) else (Nothing, RiddleMenu r)
pick g YouthMenu n = if n < length g.party then (Just (Core (DrinkYouth n)), YouthMenu) else (Nothing, YouthMenu)
pick g RetireWho n = (Nothing, if maybe False canRetire (memberAt n g.party) then HeirClass n else RetireWho)
pick g (HeirClass i) n =
  case (getAt n allClasses, memberAt i g.party) of
    (Just k, Just c) => (Nothing, if qualifies k (heirAbilities c) then HeirSex i k else HeirClass i)
    _ => (Nothing, HeirClass i)
pick g (HeirSex i k) 0 = (Nothing, HeirName i k Male "")
pick g (HeirSex i k) 1 = (Nothing, HeirName i k Female "")
pick g (HeirSex i k) _ = (Nothing, HeirSex i k)
pick g (HeirName i k x s) _ = (Just (Core (Retire i (trim s) x k)), TavernMenu)
pick g DetailPick n = (Nothing, if n < length g.party then Detail n else DetailPick)
pick g (Detail i) n =
  if not (camping g) then (Nothing, Detail i) else
  case getAt n allSlots of
    Just s => (Nothing, GearPick i s)
    Nothing => (Nothing, Detail i)
pick g (GearPick i w) 0 = (Just (Core (Unequip i w)), Detail i)
pick g (GearPick i w) (S n) =
  case getAt n (gearChoices g w) of
    Just (Unknown k) => (Just (Core (EquipUnknown k i)), Detail i)
    Just (Gear k) => (Just (Core (Equip k i)), Detail i)
    Just _ => (Nothing, GearPick i w)
    Nothing => (Nothing, GearPick i w)
pick g OptionsMenu 0 = (Just ToggleLang, OptionsMenu)
pick g OptionsMenu 1 = (Just ToggleColor, OptionsMenu)
pick g OptionsMenu _ = (Nothing, OptionsMenu)

||| One step back, as Backspace does.
export
back : Game -> Menu -> Menu
back _ (ItemTarget _) = ItemMenu
back _ BuyMenu = ShopMenu
back _ SellMenu = ShopMenu
back _ AppraiseMenu = ShopMenu
back _ BishopMenu = CampMenu
back g ItemMenu = if camping g then CampMenu else NoMenu
back g CasterMenu = if camping g then CampMenu else NoMenu
back g DetailPick = if camping g then CampMenu else NoMenu
back _ (GearPick i _) = Detail i
back _ (Detail _) = DetailPick
back _ RaceMenu = TavernMenu
back _ QuestBoard = TavernMenu
back _ QuestLog = CampMenu
back _ BookMenu = CampMenu
back _ BookMore = CampMenu
back _ (BookPage i) = if i >= bookPageSize then BookMore else BookMenu
back _ (StatsMenu _ _) = RaceMenu
back _ (ClassMenu r a) = StatsMenu r a
back _ JoinMenu = TavernMenu
back _ LeaveMenu = TavernMenu
back _ (OrderMenu t (Just _)) = OrderMenu t Nothing
back _ (OrderMenu t Nothing) = if t then TavernMenu else CampMenu
back _ ChangeWho = TavernMenu
back _ (ChangeTo _) = ChangeWho
back _ RetireWho = TavernMenu
back _ SlotMenu = CasinoMenu
back _ DrinkWho = DenMenu
back _ (DrinkMenu _) = DenMenu
back _ ArenaMenu = DenMenu
back _ TriggerWho = DenMenu
back _ (TriggerStake _) = TriggerWho
back _ PokerBet = CasinoMenu
back _ (PokerHold hs) = PokerHold hs
back _ RouletteBet = CasinoMenu
back _ (RouletteKind _) = RouletteBet
back _ (RouletteNumber s _) = RouletteKind s
back _ (HeirClass _) = RetireWho
back _ (HeirSex i _) = HeirClass i
back _ (HeirName i k _ _) = HeirSex i k
back _ (SexMenu r a _) = ClassMenu r a
back _ (NameEntry r a c _ _) = SexMenu r a c
back _ (SpellTarget i _) = SpellMenu i
back _ (FoeTarget i (Just _)) = SpellMenu i
back _ (ItemAlly i _) = BattleItems i
back _ (ItemFoe i _) = BattleItems i
back g (SpellMenu _) = if fighting g then NoMenu else CasterMenu
back _ _ = NoMenu

||| Typing a name: the keys are letters, not choices.
export
typing : Menu -> Bool
typing (NameEntry _ _ _ _ _) = True
typing (HeirName _ _ _ _) = True
typing (RouletteNumber _ _) = True
typing _ = False

||| Add a typed character to the name, if the longer name still `fits`.
export
typeChar : (String -> Bool) -> Char -> Menu -> Menu
typeChar fits c (NameEntry r a k x s) =
  let s' = s ++ pack [c] in if fits s' then NameEntry r a k x s' else NameEntry r a k x s
typeChar fits c (HeirName i k x s) =
  let s' = s ++ pack [c] in if fits s' then HeirName i k x s' else HeirName i k x s
typeChar _ c (RouletteNumber s t) =
  if isDigit c && length t < 2 then RouletteNumber s (t ++ pack [c]) else RouletteNumber s t
typeChar _ _ m = m

||| Backspace while typing: one character back, or back to the sexes.
export
erase : Menu -> Menu
erase (NameEntry r a k x s) =
  case unpack s of
    [] => SexMenu r a k
    cs => NameEntry r a k x (pack (reverse (drop 1 (reverse cs))))
erase (HeirName i k x s) =
  case unpack s of
    [] => HeirSex i k
    cs => HeirName i k x (pack (reverse (drop 1 (reverse cs))))
erase (RouletteNumber s t) =
  case unpack t of
    [] => RouletteKind s
    cs => RouletteNumber s (pack (reverse (drop 1 (reverse cs))))
erase m = m

||| The key of the n-th entry (0-based) of a menu: 1 to 9, then a to z,
||| then A to Z (the monster book has more than 35 kinds).
export
pickKey : Nat -> String
pickKey n = if n < 9 then show (S n)
             else if n < 35 then pack [chr (ord 'a' + cast n - 9)]
             else pack [chr (ord 'A' + cast n - 35)]

||| The rows the message history shows at once.
export
historyRows : Nat
historyRows = 14

||| Scroll the history `d` messages older (or newer, if negative), staying
||| within the `count` messages.
export
scroll : Int -> Nat -> Menu -> Menu
scroll d count (History n) =
  let top = cast (count `minus` historyRows)
      n' = max 0 (min top (cast n + d))
  in History (cast n')
scroll _ _ m = m

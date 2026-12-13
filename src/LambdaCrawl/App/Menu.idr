||| The menus of the app: the town's facilities, the inventory and spell
||| casting.
|||
||| A menu only collects choices; when the last choice is made, `pick`
||| hands a complete `Command` to the core, which checks it again.  This
||| module is pure, so the menu flow can be tested.
module LambdaCrawl.App.Menu

import Data.List
import Data.Maybe
import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Gear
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
  | TempleMenu
  | ItemMenu
  | ItemTarget Item       -- whom to give the potion or the gear
  | CasterMenu            -- exploring: who casts
  | SpellMenu Nat         -- the spells of this member
  | SpellTarget Nat Spell -- the ally this member's spell is aimed at
  | FoeTarget Nat (Maybe Spell) -- the group this member fights or casts at
  | UnequipMenu           -- whose gear to take off
  | SlotMenu Nat          -- this member's weapon or armour
  | OptionsMenu

public export
Eq Menu where
  NoMenu == NoMenu = True
  InnMenu == InnMenu = True
  ShopMenu == ShopMenu = True
  BuyMenu == BuyMenu = True
  SellMenu == SellMenu = True
  TempleMenu == TempleMenu = True
  ItemMenu == ItemMenu = True
  ItemTarget a == ItemTarget b = a == b
  CasterMenu == CasterMenu = True
  SpellMenu a == SpellMenu b = a == b
  SpellTarget a s == SpellTarget b t = a == b && s == t
  FoeTarget a s == FoeTarget b t = a == b && s == t
  UnequipMenu == UnequipMenu = True
  SlotMenu a == SlotMenu b = a == b
  OptionsMenu == OptionsMenu = True
  _ == _ = False

public export
Show Menu where
  show NoMenu = "NoMenu"
  show InnMenu = "InnMenu"
  show ShopMenu = "ShopMenu"
  show BuyMenu = "BuyMenu"
  show SellMenu = "SellMenu"
  show TempleMenu = "TempleMenu"
  show ItemMenu = "ItemMenu"
  show (ItemTarget i) = "ItemTarget " ++ show i
  show CasterMenu = "CasterMenu"
  show (SpellMenu i) = "SpellMenu " ++ show i
  show (SpellTarget i s) = "SpellTarget " ++ show i ++ " " ++ show s
  show (FoeTarget i s) = "FoeTarget " ++ show i ++ " " ++ show s
  show UnequipMenu = "UnequipMenu"
  show (SlotMenu i) = "SlotMenu " ++ show i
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
    Just c => let known = knownSpells c.cls c.level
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

castCommand : Game -> Nat -> Spell -> Maybe Nat -> Action
castCommand g i s t = Core (if fighting g then Give (Cast s t) else CastOutside i s t)

||| choose entry `n` (0-based) of the menu: maybe an action,
||| and the menu to show next.
export
pick : Game -> Menu -> Nat -> (Maybe Action, Menu)
pick g NoMenu _ = (Nothing, NoMenu)
pick g InnMenu 0 = (Just (Core Lodge), NoMenu)
pick g InnMenu _ = (Nothing, InnMenu)
pick g ShopMenu 0 = (Nothing, BuyMenu)
pick g ShopMenu 1 = (Nothing, SellMenu)
pick g ShopMenu _ = (Nothing, ShopMenu)
pick g BuyMenu n = (Just (Core (Buy n)), BuyMenu)
pick g SellMenu n = (Just (Core (Sell n)), SellMenu)
pick g TempleMenu n = (Just (Core (Care n)), TempleMenu)
pick g ItemMenu n =
  let st = stacks g.inventory in
  if n == length st then (Nothing, UnequipMenu) else
  case memberAt n st of
    Just (Potion, _) => (Nothing, ItemTarget Potion)
    Just (Antidote, _) => (Nothing, ItemTarget Antidote)
    Just (Gear k, _) => (Nothing, ItemTarget (Gear k))
    _ => (Nothing, ItemMenu)
pick g (ItemTarget Potion) n = (Just (Core (PotionOn n)), ItemMenu)
pick g (ItemTarget Antidote) n = (Just (Core (AntidoteOn n)), ItemMenu)
pick g (ItemTarget (Gear k)) n = (Just (Core (Equip k n)), ItemMenu)
pick g (ItemTarget _) _ = (Nothing, ItemMenu)
pick g CasterMenu n =
  if not (maybe False canAct (memberAt n g.party)) || null (spellsFor g n) then (Nothing, CasterMenu) else (Nothing, SpellMenu n)
pick g (SpellMenu i) n =
  case memberAt n (spellsFor g i) of
    Nothing => (Nothing, SpellMenu i)
    Just s => if maybe True (\c => c.sp < spellCost s) (memberAt i g.party) then (Nothing, SpellMenu i) else
              if aim s == OneAlly then (Nothing, SpellTarget i s) else
              if aim s == OneFoe && length (groupsStanding g) > 1 then (Nothing, FoeTarget i (Just s)) else
              (Just (castCommand g i s Nothing), NoMenu)
pick g (SpellTarget i s) n =
  if maybe False alive (memberAt n g.party)
     then (Just (castCommand g i s (Just n)), NoMenu)
     else (Nothing, SpellTarget i s)
pick g (FoeTarget i s) n =
  case getAt n (groupsStanding g) of
    Nothing => (Nothing, FoeTarget i s)
    Just j => (Just (Core (Give (maybe (Fight j) (\sp => Cast sp (Just j)) s))), NoMenu)
pick g UnequipMenu n =
  case memberAt n g.party of
    Just c => if isJust c.wielded || isJust c.worn then (Nothing, SlotMenu n) else (Nothing, UnequipMenu)
    Nothing => (Nothing, UnequipMenu)
pick g (SlotMenu i) 0 = (Just (Core (Unequip i True)), SlotMenu i)
pick g (SlotMenu i) 1 = (Just (Core (Unequip i False)), SlotMenu i)
pick g (SlotMenu i) _ = (Nothing, SlotMenu i)
pick g OptionsMenu 0 = (Just ToggleLang, OptionsMenu)
pick g OptionsMenu 1 = (Just ToggleColor, OptionsMenu)
pick g OptionsMenu _ = (Nothing, OptionsMenu)

||| One step back, as Backspace does.
export
back : Game -> Menu -> Menu
back _ (ItemTarget _) = ItemMenu
back _ BuyMenu = ShopMenu
back _ SellMenu = ShopMenu
back _ UnequipMenu = ItemMenu
back _ (SlotMenu _) = UnequipMenu
back _ (SpellTarget i _) = SpellMenu i
back _ (FoeTarget i (Just _)) = SpellMenu i
back g (SpellMenu _) = if fighting g then NoMenu else CasterMenu
back _ _ = NoMenu

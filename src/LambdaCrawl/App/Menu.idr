||| The menus of the app: the shop, the inventory and spell casting.
|||
||| A menu only collects choices; when the last choice is made, `pick`
||| hands a complete `Command` to the core, which checks it again.  This
||| module is pure, so the menu flow can be tested.
module LambdaCrawl.App.Menu

import Data.List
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
  | ShopMenu
  | ItemMenu
  | ItemTarget Item       -- whom to give the potion or the gear
  | CasterMenu            -- exploring: who casts
  | SpellMenu Nat         -- the spells of this member
  | SpellTarget Nat Spell -- the ally this member's spell is aimed at

public export
Eq Menu where
  NoMenu == NoMenu = True
  ShopMenu == ShopMenu = True
  ItemMenu == ItemMenu = True
  ItemTarget a == ItemTarget b = a == b
  CasterMenu == CasterMenu = True
  SpellMenu a == SpellMenu b = a == b
  SpellTarget a s == SpellTarget b t = a == b && s == t
  _ == _ = False

public export
Show Menu where
  show NoMenu = "NoMenu"
  show ShopMenu = "ShopMenu"
  show ItemMenu = "ItemMenu"
  show (ItemTarget i) = "ItemTarget " ++ show i
  show CasterMenu = "CasterMenu"
  show (SpellMenu i) = "SpellMenu " ++ show i
  show (SpellTarget i s) = "SpellTarget " ++ show i ++ " " ++ show s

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

||| The spells member `i` may choose from now: all known ones in battle,
||| only those usable outside battle otherwise.
export
spellsFor : Game -> Nat -> List Spell
spellsFor g i =
  case memberAt i g.party of
    Nothing => []
    Just c => let known = knownSpells c.cls c.level
              in if fighting g then known else filter outsideBattle known

castCommand : Game -> Nat -> Spell -> Maybe Nat -> Command
castCommand g i s t = if fighting g then Give (Cast s t) else CastOutside i s t

||| Choose entry `n` (0-based) of the menu: maybe a command for the core,
||| and the menu to show next.
export
pick : Game -> Menu -> Nat -> (Maybe Command, Menu)
pick g NoMenu _ = (Nothing, NoMenu)
pick g ShopMenu n = (Just (Buy n), ShopMenu)
pick g ItemMenu n =
  case memberAt n (stacks g.inventory) of
    Just (Potion, _) => (Nothing, ItemTarget Potion)
    Just (Gear k, _) => (Nothing, ItemTarget (Gear k))
    _ => (Nothing, ItemMenu)
pick g (ItemTarget Potion) n = (Just (PotionOn n), ItemMenu)
pick g (ItemTarget (Gear k)) n = (Just (Equip k n), ItemMenu)
pick g (ItemTarget _) _ = (Nothing, ItemMenu)
pick g CasterMenu n =
  if not (maybe False alive (memberAt n g.party)) || null (spellsFor g n) then (Nothing, CasterMenu) else (Nothing, SpellMenu n)
pick g (SpellMenu i) n =
  case memberAt n (spellsFor g i) of
    Nothing => (Nothing, SpellMenu i)
    Just s => if maybe True (\c => c.sp < spellCost s) (memberAt i g.party) then (Nothing, SpellMenu i) else
              if aim s == OneAlly
                 then (Nothing, SpellTarget i s)
                 else (Just (castCommand g i s Nothing), NoMenu)
pick g (SpellTarget i s) n =
  if maybe False alive (memberAt n g.party)
     then (Just (castCommand g i s (Just n)), NoMenu)
     else (Nothing, SpellTarget i s)

||| One step back, as Backspace does.
export
back : Game -> Menu -> Menu
back _ (ItemTarget _) = ItemMenu
back _ (SpellTarget i _) = SpellMenu i
back g (SpellMenu _) = if fighting g then NoMenu else CasterMenu
back _ _ = NoMenu

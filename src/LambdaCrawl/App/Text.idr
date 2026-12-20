||| The words the player reads, one catalogue per language.  Core has no
||| words of its own; everything on screen comes from a `Catalog`.
module LambdaCrawl.App.Text

import LambdaCrawl.App.Config
import LambdaCrawl.App.Label
import LambdaCrawl.App.Lang
import LambdaCrawl.App.Text.En as En
import LambdaCrawl.App.Text.Ja as Ja
import LambdaCrawl.Core.Class
import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Spell
import LambdaCrawl.Render.Theme
import TermUI.Len
import TermUI.Width

%default total

||| How hurt a living member is: 0 above half HP, 1 at half or below,
||| 2 at a quarter or below.
export
hpLevel : Int -> Int -> Nat
hpLevel hp m = if m <= 0 || 4 * hp <= m then 2 else if 2 * hp <= m then 1 else 0

||| How many of `w` columns the HP bar fills: the share of HP left, rounded
||| up, so a living member always shows at least one.
export
hpBar : Int -> Int -> Int -> Int
hpBar w hp m = if m <= 0 || hp <= 0 then 0 else max 1 (min w ((w * hp + m - 1) `div` m))

||| A string cut after `n` columns; a wide character that starts before the
||| cut goes to the first part.
export
splitCols : Int -> String -> (String, String)
splitCols n s = go 0 [] (unpack s)
  where
    go : Int -> List Char -> List Char -> (String, String)
    go _ acc [] = (pack (reverse acc), "")
    go used acc (c :: cs) =
      if used >= n then (pack (reverse acc), pack (c :: cs))
      else go (used + cast (charWidth c)) (c :: acc) cs

public export
record Catalog where
  constructor MkCatalog
  monsterName : MonsterKind -> String
  gearName : GearKind -> String
  itemName : Item -> String
  placeName : Place -> String
  facilityName : Facility -> String
  label : Label -> String
  className : Class -> String
  spellName : Spell -> String
  orderName : Order -> String
  noteText : Note -> String
  dirName : Dir -> String
  inventoryText : List Item -> String
  exploreGuide : String
  menuGuide : String
  shopTitle : Nat -> String
  itemsTitle : String
  noItems : String
  giveTitle : Item -> String
  casterTitle : String
  spellsTitle : String -> String
  targetTitle : Spell -> String
  noSpells : String
  defeatGuide : String
  place : Place -> Int -> Int -> String
  heading : Dir -> Nat -> Nat -> Nat -> String
  dead : String
  poisonMark : String
  paralysisMark : String
  roundTitle : Nat -> String
  ||| A group on the screen: its number from 1, kind, standing and asleep.
  groupLine : Nat -> MonsterKind -> Nat -> Nat -> String
  groupTitle : String
  asksOrder : String -> String
  fightKey : String
  parryKey : String
  castKey : String
  runKey : String
  battleHelp : String
  partyNames : List String
  farewell : String
  argError : ArgError -> String
  optionsTitle : String
  languageLabel : String
  langName : String
  saveUnreadable : String
  colorLabel : String
  colorName : ColorMode -> String
  writeFailed : String -> String
  noTerminal : String -> String

export
en : Catalog
en = MkCatalog
  En.monsterName
  En.gearName
  En.itemName
  En.placeName
  En.facilityName
  En.label
  En.className
  En.spellName
  En.orderName
  En.noteText
  En.dirName
  En.inventoryText
  En.exploreGuide
  En.menuGuide
  En.shopTitle
  En.itemsTitle
  En.noItems
  En.giveTitle
  En.casterTitle
  En.spellsTitle
  En.targetTitle
  En.noSpells
  En.defeatGuide
  En.place
  En.heading
  En.dead
  En.poisonMark
  En.paralysisMark
  En.roundTitle
  En.groupLine
  En.groupTitle
  En.asksOrder
  En.fightKey
  En.parryKey
  En.castKey
  En.runKey
  En.battleHelp
  En.partyNames
  En.farewell
  En.argError
  En.optionsTitle
  En.languageLabel
  En.langName
  En.saveUnreadable
  En.colorLabel
  En.colorName
  En.writeFailed
  En.noTerminal

export
ja : Catalog
ja = MkCatalog
  Ja.monsterName
  Ja.gearName
  Ja.itemName
  Ja.placeName
  Ja.facilityName
  Ja.label
  Ja.className
  Ja.spellName
  Ja.orderName
  Ja.noteText
  Ja.dirName
  Ja.inventoryText
  Ja.exploreGuide
  Ja.menuGuide
  Ja.shopTitle
  Ja.itemsTitle
  Ja.noItems
  Ja.giveTitle
  Ja.casterTitle
  Ja.spellsTitle
  Ja.targetTitle
  Ja.noSpells
  Ja.defeatGuide
  Ja.place
  Ja.heading
  Ja.dead
  Ja.poisonMark
  Ja.paralysisMark
  Ja.roundTitle
  Ja.groupLine
  Ja.groupTitle
  Ja.asksOrder
  Ja.fightKey
  Ja.parryKey
  Ja.castKey
  Ja.runKey
  Ja.battleHelp
  Ja.partyNames
  Ja.farewell
  Ja.argError
  Ja.optionsTitle
  Ja.languageLabel
  Ja.langName
  Ja.saveUnreadable
  Ja.colorLabel
  Ja.colorName
  Ja.writeFailed
  Ja.noTerminal

export
catalog : Lang -> Catalog
catalog English = en
catalog Japanese = ja

||| Words joined by spaces into lines at most `w` columns wide; a word wider
||| than a line gets a line of its own.
export
wrapWords : Int -> List String -> List String
wrapWords w = go ""
  where
    width : String -> Int
    width s = cast (stringWidth s)

    go : String -> List String -> List String
    go cur [] = if cur == "" then [] else [cur]
    go cur (x :: xs) =
      if cur == "" then go x xs else
      let joined = cur ++ " " ++ x
      in if width joined <= w then go joined xs else cur :: go x xs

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
import Data.List
import Data.Fin
import Data.String
import TermUI.Kinsoku
import TermUI.Len
import TermUI.Width

%default total

||| What kind of news a note is, for its colour in the log.
public export
data Tone
  = Plain
  | Harm    -- the party suffers
  | Strike  -- the monsters suffer
  | Boon    -- the party is healed or helped
  | Glory   -- rewards: victory, levels, gold and finds
  | Quiet   -- small things: a bump, a miss

export
Eq Tone where
  Plain == Plain = True
  Harm == Harm = True
  Strike == Strike = True
  Boon == Boon = True
  Glory == Glory = True
  Quiet == Quiet = True
  _ == _ = False

export
Show Tone where
  show Plain = "Plain"
  show Harm = "Harm"
  show Strike = "Strike"
  show Boon = "Boon"
  show Glory = "Glory"
  show Quiet = "Quiet"

export
noteTone : Note -> Tone
noteTone (FoeHit _ _ _) = Harm
noteTone (FoeBolt _ _ _) = Harm
noteTone (Fallen _) = Harm
noteTone (Poisoned _) = Harm
noteTone (Paralyzed _) = Harm
noteTone (FellAsleep _) = Harm
noteTone (Silenced _) = Harm
noteTone (Petrified _) = Harm
noteTone (Drained _ _) = Harm
noteTone (Chilled _ _) = Harm
noteTone (Burned _ _) = Harm
noteTone (TrapHurt _ _) = Harm
noteTone (NeedleHurt _ _) = Harm
noteTone (PoisonAche _) = Harm
noteTone (AgedByTouch _) = Harm
noteTone (Withered _ _) = Harm
noteTone (DiedOfAge _) = Harm
noteTone (GoneForGood _) = Harm
noteTone (CurseStruck _ _) = Harm
noteTone (Collapsed _ _ _) = Harm
noteTone (Shot _) = Harm
noteTone (Imprisoned _) = Harm
noteTone Wiped = Harm
noteTone ArenaLost = Harm
noteTone (Hit _ _ _) = Strike
noteTone (FoeHurt _ _) = Strike
noteTone (Critical _ _) = Strike
noteTone (Slain _) = Strike
noteTone (Slept _ _) = Strike
noteTone (Weakened _) = Strike
noteTone DragonSlain = Strike
noteTone (Healed _ _) = Boon
noteTone (Cured _) = Boon
noteTone (Raised _) = Boon
noteTone (Revived _) = Boon
noteTone (Treated _) = Boon
noteTone (Unpetrified _) = Boon
noteTone (UsedAntidote _) = Boon
noteTone (UsedHerb _ _) = Boon
noteTone (UsedPotion _ _) = Boon
noteTone (SpRestored _ _) = Boon
noteTone (Resisted _) = Boon
noteTone (Dodged _) = Boon
noteTone (Warded _ _) = Boon
noteTone (PartyWarded _) = Boon
noteTone PartyHasted = Boon
noteTone PartyBlessed = Boon
noteTone Sanctified = Boon
noteTone (Victory _ _) = Glory
noteTone (LevelUp _ _) = Glory
noteTone (Grew _ _) = Glory
noteTone (FoundGold _) = Glory
noteTone (FoundItem _) = Glory
noteTone (QuestDone _ _ _) = Glory
noteTone (ArenaWon _ _) = Glory
noteTone (ArenaChampion _) = Glory
noteTone Triumphed = Glory
noteTone Bumped = Quiet
noteTone ThroughDoor = Quiet
noteTone (Miss _ _) = Quiet
noteTone (FoeMiss _ _) = Quiet
noteTone (Fizzled _) = Quiet
noteTone NothingHere = Quiet
noteTone _ = Plain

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

||| The longest name, in columns: 8 wide characters, or 16 narrow ones.
export
nameLimit : Int
nameLimit = 16

||| A name cut to `w` columns, ending in "…" when it is cut; a wide
||| character that would cross the end goes as well.
export
fitName : Int -> String -> String
fitName w s =
  if cast (stringWidth s) <= w then s else pack (go (w - 1) (unpack s)) ++ "…"
  where
    go : Int -> List Char -> List Char
    go _ [] = []
    go room (c :: cs) = let cw = cast (charWidth c) in if cw > room then [] else c :: go (room - cw) cs

||| The columns for names in a panel `panel` wide, when the rest of the
||| rows take these widths: what the widest leaves, at least 6 and at most
||| the longest name, the same for every row.
export
nameColumns : Int -> List Int -> Int
nameColumns panel others = max 6 (min nameLimit (panel - foldr max 0 others))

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
  terminalSize : (cols, rows, minCols, minRows : Int) -> String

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
  En.terminalSize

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
  Ja.terminalSize

export
catalog : Lang -> Catalog
catalog English = en
catalog Japanese = ja

||| A line of the log cut into lines at most `w` columns wide, the later
||| ones indented by one column.  A line breaks at its last space that
||| fits; with no space it breaks between characters, keeping the kinsoku
||| rules (no "、" or "っ" at the start of a line, no "「" at the end).
export
wrapCells : Int -> String -> List String
wrapCells w s = go (length (unpack s)) "" (unpack s)
  where
    cellsOf : List Char -> Int
    cellsOf cs = cast (stringWidth (pack cs))

    -- The longest prefix of `cs` that fits in `room` columns.
    fit : Int -> List Char -> Nat
    fit room cs = go' 0 0 cs
      where
        go' : Nat -> Int -> List Char -> Nat
        go' n _ [] = n
        go' n used (c :: rest) =
          let used' = used + cast (stringWidth (pack [c]))
          in if used' > room then n else go' (S n) used' rest

    lastSpace : List Char -> Maybe Nat
    lastSpace cs = map (\i => length cs `minus` S (finToNat i)) (findIndex (== ' ') (reverse cs))

    -- `fuel` bounds the lines: every line takes at least one character.
    go : Nat -> String -> List Char -> List String
    go Z indent cs = [indent ++ pack cs]
    go (S fuel) indent cs =
      let room = w - cast (length indent)
      in if room <= 0 || cellsOf cs <= room then [indent ++ pack cs] else
         let n = fit room cs
             headCs = take n cs
             cut = case lastSpace headCs of
                     Just i => if i > 0 then i else holdBack n cs
                     Nothing => holdBack n cs
             cut' = if cut == 0 then max 1 n else cut
             line = pack (take cut' cs)
             rest = dropWhile (== ' ') (drop cut' cs)
         in (indent ++ trim line) :: (if null rest then [] else go fuel " " rest)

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

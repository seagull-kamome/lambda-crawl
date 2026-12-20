||| The flash of a blow in battle: which monsters or which member light up
||| for a moment as a note of the round appears, and in what colour.
|||
||| Copyright 2026, Hattori,Hiroki. All rights reserved.
||| This module was licensed by BSD3. see LICENSE file for detail.
module LambdaCrawl.Render.Flash

import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Spell

%default total

||| What lights up: the monsters of a kind, in a colour, or a member's row.
public export
data Flash = Struck MonsterKind (Int, Int, Int) | Wounded String

public export
Eq Flash where
  Struck k c == Struck k' c' = k == k' && c == c'
  Wounded n == Wounded n' = n == n'
  _ == _ = False

public export
Show Flash where
  show (Struck k c) = "Struck " ++ show k ++ " " ++ show c
  show (Wounded n) = "Wounded " ++ show n

||| The colour a spell strikes with; a weapon strikes white.
export
spellRGB : Spell -> (Int, Int, Int)
spellRGB FireBolt = (255, 196, 96)
spellRGB FlameLance = (255, 196, 96)
spellRGB Inferno = (255, 196, 96)
spellRGB Meteor = (255, 196, 96)
spellRGB Blizzard = (176, 232, 255)
spellRGB Thunder = (255, 252, 150)
spellRGB HolyLight = (255, 246, 214)
spellRGB _ = (255, 255, 255)

||| The flash for the newest of the shown notes (newest first): a weapon's
||| hit flashes the monster white, a spell's in the colour of the spell
||| cast last before it, and a monster's hit flashes the member's row.
export
flashOf : List Note -> Maybe Flash
flashOf (Hit _ k _ :: _) = Just (Struck k (255, 255, 255))
flashOf (FoeHurt k _ :: older) = Just (Struck k (maybe (255, 255, 255) spellRGB (lastSpell older)))
  where
    lastSpell : List Note -> Maybe Spell
    lastSpell [] = Nothing
    lastSpell (SpellCast _ s :: _) = Just s
    lastSpell (Encounter _ :: _) = Nothing
    lastSpell (_ :: ns) = lastSpell ns
flashOf (FoeHit _ n _ :: _) = Just (Wounded n)
flashOf _ = Nothing

||| The member whose row a flash lights up, if any.
export
woundedName : Maybe Flash -> Maybe String
woundedName (Just (Wounded n)) = Just n
woundedName _ = Nothing

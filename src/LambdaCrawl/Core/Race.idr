||| Races and the six abilities, from 3 to 18, and what they are worth.
module LambdaCrawl.Core.Race

import Data.List
import LambdaCrawl.Core.Class

%default total

public export
data Sex = Male | Female

public export
Eq Sex where
  Male == Male = True
  Female == Female = True
  _ == _ = False

public export
Show Sex where
  show Male = "Male"
  show Female = "Female"

public export
data Race = Human | Elf | Dwarf | Gnome | Hobbit

public export
Eq Race where
  Human == Human = True
  Elf == Elf = True
  Dwarf == Dwarf = True
  Gnome == Gnome = True
  Hobbit == Hobbit = True
  _ == _ = False

public export
Show Race where
  show Human = "Human"
  show Elf = "Elf"
  show Dwarf = "Dwarf"
  show Gnome = "Gnome"
  show Hobbit = "Hobbit"

||| Every race, in the order the tavern offers them.
export
allRaces : List Race
allRaces = [Human, Elf, Dwarf, Gnome, Hobbit]

||| Strength, intelligence, piety, vitality, agility and luck.
public export
record Abilities where
  constructor MkAbilities
  str, iq, piety, vit, agi, luck : Int

public export
Eq Abilities where
  a == b = toList a == toList b
    where
      toList : Abilities -> List Int
      toList x = [x.str, x.iq, x.piety, x.vit, x.agi, x.luck]

public export
Show Abilities where
  show a = "MkAbilities " ++ show a.str ++ " " ++ show a.iq ++ " " ++ show a.piety ++ " "
           ++ show a.vit ++ " " ++ show a.agi ++ " " ++ show a.luck

||| The six values in screen order.
export
abilityList : Abilities -> List Int
abilityList a = [a.str, a.iq, a.piety, a.vit, a.agi, a.luck]

||| Rebuild from the six values in screen order.
export
fromList : List Int -> Maybe Abilities
fromList [s, i, p, v, a, l] = Just (MkAbilities s i p v a l)
fromList _ = Nothing

||| What a race starts with, before the bonus points.
export
raceBase : Race -> Abilities
raceBase Human = MkAbilities 8 8 5 8 8 9
raceBase Elf = MkAbilities 7 10 10 6 9 6
raceBase Dwarf = MkAbilities 10 7 10 10 5 6
raceBase Gnome = MkAbilities 7 7 10 8 10 7
raceBase Hobbit = MkAbilities 5 7 7 6 10 15

||| The abilities of a member made before races came: all worth nothing
||| either way, so such a member is as strong as before.
export
standard : Class -> Abilities
standard Fighter = MkAbilities 13 8 8 12 10 9
standard Thief = MkAbilities 10 9 8 10 13 10
standard Priest = MkAbilities 10 9 13 10 9 9
standard Mage = MkAbilities 8 13 9 9 10 9
standard Samurai = MkAbilities 13 10 8 12 10 9
standard Lord = MkAbilities 13 8 12 12 9 10
standard Ninja = MkAbilities 11 11 11 11 13 11
standard Bishop = MkAbilities 8 12 12 9 9 9

||| What an ability is worth: 0 from 8 to 13.
export
modifier : Int -> Int
modifier v =
  if v >= 18 then 3 else if v >= 16 then 2 else if v >= 14 then 1
  else if v <= 5 then -2 else if v <= 7 then -1 else 0

||| The highest an ability can be.
export
abilityMax : Int
abilityMax = 18

||| The least each ability must be for the class; 3 asks nothing.
export
requirement : Class -> Abilities
requirement Fighter = MkAbilities 11 3 3 3 3 3
requirement Thief = MkAbilities 3 3 3 3 11 3
requirement Priest = MkAbilities 3 3 11 3 3 3
requirement Mage = MkAbilities 3 11 3 3 3 3
requirement Samurai = MkAbilities 12 10 3 12 10 3
requirement Lord = MkAbilities 12 3 12 12 3 10
requirement Ninja = MkAbilities 11 11 11 11 11 11
requirement Bishop = MkAbilities 3 12 12 3 3 3

||| Whether these abilities allow the class.
export
qualifies : Class -> Abilities -> Bool
qualifies c a = all id (zipWith (<=) (abilityList (requirement c)) (abilityList a))

||| Abilities a race could have: none below its base or above 18.
export
withinRace : Race -> Abilities -> Bool
withinRace r a = all id (zipWith (\b, v => v >= b && v <= abilityMax) (abilityList (raceBase r)) (abilityList a))

||| The bonus points spent on top of the race's base.
export
spent : Race -> Abilities -> Int
spent r a = sum (abilityList a) - sum (abilityList (raceBase r))

||| Add a point to ability `n` (in screen order), up to 18.
export
raise : Nat -> Abilities -> Abilities
raise n a = maybe a id (fromList (bump n (abilityList a)))
  where
    bump : Nat -> List Int -> List Int
    bump _ [] = []
    bump Z (v :: vs) = min abilityMax (v + 1) :: vs
    bump (S k) (v :: vs) = v :: bump k vs

||| Take a point from ability `n` (in screen order), down to 3.
export
lower : Nat -> Abilities -> Abilities
lower n a = maybe a id (fromList (drop1 n (abilityList a)))
  where
    drop1 : Nat -> List Int -> List Int
    drop1 _ [] = []
    drop1 Z (v :: vs) = max 3 (v - 1) :: vs
    drop1 (S k) (v :: vs) = v :: drop1 k vs

||| The age, in years, a new member of this race starts at.
export
startAge : Race -> Nat
startAge Human = 18
startAge Elf = 40
startAge Dwarf = 30
startAge Gnome = 30
startAge Hobbit = 20

||| The age from which the years take their toll.
export
oldAge : Race -> Nat
oldAge Human = 50
oldAge Elf = 200
oldAge Dwarf = 100
oldAge Gnome = 80
oldAge Hobbit = 60

||| The age past which old age may take a member.
export
lifespan : Race -> Nat
lifespan Human = 70
lifespan Elf = 300
lifespan Dwarf = 150
lifespan Gnome = 120
lifespan Hobbit = 90

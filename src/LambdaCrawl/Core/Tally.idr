||| The monster book and the tallies of the adventure, counted from the
||| notes as they are added: what was met and slain, battles fought and won.
module LambdaCrawl.Core.Tally

import Data.List
import Data.String
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Note

%default total

||| Each kind of monster met, in the order first met: the times met and
||| how many were slain.
public export
Bestiary : Type
Bestiary = List (MonsterKind, Nat, Nat)

public export
record Tally where
  constructor MkTally
  battles : Nat
  wins : Nat
  fled : Nat
  slain : Nat
  ||| Members who fell.
  fallen : Nat
  wipes : Nat
  ||| Gold from victories and found lying about.
  goldWon : Nat

export
Eq Tally where
  a == b = [a.battles, a.wins, a.fled, a.slain, a.fallen, a.wipes, a.goldWon]
           == [b.battles, b.wins, b.fled, b.slain, b.fallen, b.wipes, b.goldWon]

export
Show Tally where
  show a = "MkTally " ++ unwords (map show [a.battles, a.wins, a.fled, a.slain, a.fallen, a.wipes, a.goldWon])

export
noTally : Tally
noTally = MkTally 0 0 0 0 0 0 0

bump : MonsterKind -> (Nat -> Nat) -> (Nat -> Nat) -> Bestiary -> Bestiary
bump k f g [] = [(k, f 0, g 0)]
bump k f g ((j, m, s) :: rest) = if j == k then (j, f m, g s) :: rest else (j, m, s) :: bump k f g rest

||| What a note teaches the book: each kind in an encounter is met once
||| more, each one slain counts.
export
learn : Bestiary -> Note -> Bestiary
learn b (Encounter gs) = foldl (\acc, k => bump k S id acc) b (nub (map fst gs))
learn b (Slain k) = bump k id S b
learn b _ = b

export
tallyNote : Tally -> Note -> Tally
tallyNote t (Encounter _) = { battles $= S } t
tallyNote t (Victory _ gold) = { wins $= S, goldWon $= (+ gold) } t
tallyNote t Escaped = { fled $= S } t
tallyNote t (Slain _) = { slain $= S } t
tallyNote t (Fallen _) = { fallen $= S } t
tallyNote t Wiped = { wipes $= S } t
tallyNote t (FoundGold n) = { goldWon $= (+ n) } t
tallyNote t _ = t

||| The times met and slain of a kind; (0, 0) for one never met.
export
seenOf : MonsterKind -> Bestiary -> (Nat, Nat)
seenOf k b = maybe (0, 0) id (lookup k (map (\(j, m, s) => (j, (m, s))) b))

||| How much the book tells of a kind slain this many times: 0 its name
||| only, 1 its HP, AC and reward, 2 its attack and speed too, 3 its ways.
export
loreLevel : Nat -> Nat
loreLevel s = if s >= 10 then 3 else if s >= 5 then 2 else if s >= 1 then 1 else 0

||| The kills at which the book tells more next; 0 once it tells all.
export
loreNext : Nat -> Nat
loreNext s = if s >= 10 then 0 else if s >= 5 then 10 else if s >= 1 then 5 else 1

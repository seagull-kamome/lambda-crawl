||| Turn-based battles against one group of monsters.
|||
||| The party gives one order per living member; when every member has
||| one, `fightRound` resolves the round.  Every actor rolls initiative
||| (members: level + 1d6, monsters: speed + 1d6) and acts from highest to
||| lowest, members first on a tie and then in party order.  Targets are
||| drawn when the actor acts, from whoever is still standing, so an
||| attack is never wasted on a corpse.
module LambdaCrawl.Core.Combat

import Data.List
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Party
import LambdaCrawl.Core.Rng

%default total

public export
data Order = Fight | Parry | Cast

public export
Eq Order where
  Fight == Fight = True
  Parry == Parry = True
  Cast == Cast = True
  _ == _ = False

public export
Show Order where
  show Fight = "Fight"
  show Parry = "Parry"
  show Cast = "Cast"

public export
record Battle where
  constructor MkBattle
  kind : MonsterKind
  ||| The HP of each monster of the group; 0 or less is dead.
  foes : List Int
  ||| Orders so far, one per living member in party order.
  orders : List Order
  round : Nat

public export
data Outcome = Ongoing | Won | Lost | Fled

public export
Eq Outcome where
  Ongoing == Ongoing = True
  Won == Won = True
  Lost == Lost = True
  Fled == Fled = True
  _ == _ = False

public export
Show Outcome where
  show Ongoing = "Ongoing"
  show Won = "Won"
  show Lost = "Lost"
  show Fled = "Fled"

||| Indices of the monsters still standing.
export
livingFoes : List Int -> List Nat
livingFoes = go 0
  where
    go : Nat -> List Int -> List Nat
    go _ [] = []
    go i (h :: hs) = if h > 0 then i :: go (S i) hs else go (S i) hs

export
startBattle : MonsterKind -> Rng -> (Battle, Rng)
startBattle k g =
  let st = stats k
      (extra, g1) = uniform (S (st.maxCount `minus` st.minCount)) g
      (hps, g2) = rollAll (st.minCount + extra) st.hitDice g1
  in (MkBattle k hps [] 1, g2)
  where
    rollAll : Nat -> Dice -> Rng -> (List Int, Rng)
    rollAll Z _ g = ([], g)
    rollAll (S n) d g =
      let (h, g') = roll d g
          (rest, g'') = rollAll n d g'
      in (max 1 h :: rest, g'')

||| The member whose order is asked for next, while orders are missing.
export
chooser : List Character -> Battle -> Maybe Nat
chooser party b = memberAt (length b.orders) (livingIndices party)

||| Whether member `i` may take this order now.
export
canOrder : List Character -> Nat -> Order -> Bool
canOrder party i Fight = elem i (frontRow party)
canOrder party i Parry = True
canOrder party i Cast =
  case memberAt i party of
    Just c => casts c.cls && c.sp > 0
    Nothing => False

||| Record the order of the current chooser if it is allowed.
export
giveOrder : List Character -> Order -> Battle -> Maybe Battle
giveOrder party o b = do
  i <- chooser party b
  if canOrder party i o then Just ({ orders $= (++ [o]) } b) else Nothing

||| Take back the last order.
export
undoOrder : Battle -> Battle
undoOrder b = { orders := take (length b.orders `minus` 1) b.orders } b

-------------------------------------------------------------------------------
-- Resolving a round

data Actor = Member Nat Order | Foe Nat

record RoundState where
  constructor MkRound
  crew : List Character
  foeHp : List Int
  gen : Rng
  ||| Oldest first.
  log : List Note
  parrying : List Nat

say : Note -> RoundState -> RoundState
say n = { log $= (++ [n]) }

||| Apply `damage` to monster `j` and note a kill.
woundFoe : MonsterKind -> Nat -> Int -> RoundState -> RoundState
woundFoe k j dmg st =
  let foes' = updateAt j (\h => h - dmg) st.foeHp
      dead = maybe False (<= 0) (memberAt j foes')
      st' : RoundState = { foeHp := foes' } st
  in if dead then say (Slain k) st' else st'

pickFoe : RoundState -> (Maybe Nat, RoundState)
pickFoe st = let (j, g) = pick (livingFoes st.foeHp) st.gen in (j, { gen := g } st)

melee : MonsterKind -> Character -> RoundState -> RoundState
melee k c st =
  case pickFoe st of
    (Nothing, st') => st'
    (Just j, st') =>
      let (d20, g1) = roll (MkDice 1 20 0) st'.gen
      in if d20 + toHit c >= (stats k).ac
            then let (dmg, g2) = roll (weapon c.cls) g1
                     dmg' = max 1 dmg
                 in woundFoe k j dmg' (say (Hit c.name k dmg') ({ gen := g2 } st'))
            else say (Miss c.name k) ({ gen := g1 } st')

||| The living member who lacks the most HP.
mostWounded : List Character -> Maybe Nat
mostWounded cs = go 0 Nothing 0 cs
  where
    go : Nat -> Maybe Nat -> Int -> List Character -> Maybe Nat
    go _ best _ [] = best
    go i best lack (c :: rest) =
      let l = c.maxHp - c.hp
      in if alive c && l > lack then go (S i) (Just i) l rest else go (S i) best lack rest

spendSp : Nat -> RoundState -> RoundState
spendSp i = { crew $= updateAt i ({ sp $= (`minus` 1) }) }

castSpell : MonsterKind -> Nat -> Character -> RoundState -> RoundState
castSpell k i c st =
  if c.sp == 0 then st else
  case c.cls of
    Mage =>
      case pickFoe st of
        (Nothing, st') => st'
        (Just j, st') =>
          let (dmg, g) = roll (MkDice 2 6 0) st'.gen
          in woundFoe k j dmg (say (Bolt c.name k dmg) (spendSp i ({ gen := g } st')))
    Priest =>
      case mostWounded st.crew of
        Nothing => st
        Just t =>
          let (amount, g) = roll (MkDice 1 8 (cast c.level)) st.gen
              target = maybe c id (memberAt t st.crew)
              healed = min amount (target.maxHp - target.hp)
              st' = spendSp i ({ gen := g } st)
          in say (Heal c.name target.name healed)
               ({ crew $= updateAt t ({ hp $= (+ healed) }) } st')
    _ => st

foeAttack : MonsterKind -> RoundState -> RoundState
foeAttack k st =
  let (target, g0) = pick (frontRow st.crew) st.gen
  in case target >>= \t => map (\c => (t, c)) (memberAt t st.crew) of
       Nothing => { gen := g0 } st
       Just (t, c) =>
         let st0 = { gen := g0 } st
             ac = baseAc c.cls + (if elem t st.parrying then 4 else 0)
             (d20, g1) = roll (MkDice 1 20 0) g0
         in if d20 + (stats k).toHit >= ac
               then let (dmg, g2) = roll (stats k).damage g1
                        dmg' = max 1 dmg
                        hp' = max 0 (c.hp - dmg')
                        st1 = say (FoeHit k c.name dmg')
                                ({ gen := g2, crew $= updateAt t ({ hp := hp' }) } st0)
                    in if hp' == 0 then say (Fallen c.name) st1 else st1
               else say (FoeMiss k c.name) ({ gen := g1 } st0)

act : MonsterKind -> RoundState -> Actor -> RoundState
act k st (Member i o) =
  case memberAt i st.crew of
    Nothing => st
    Just c =>
      if not (alive c) || null (livingFoes st.foeHp) then st else
      case o of
        Fight => melee k c st
        Parry => st
        Cast => castSpell k i c st
act k st (Foe j) =
  if maybe False (> 0) (memberAt j st.foeHp) && not (null (livingIndices st.crew))
     then foeAttack k st
     else st

||| Initiative: (roll, tie-break, actor); members break ties first.
initiative : MonsterKind -> List (Nat, Order) -> List Nat -> List Character -> Rng
          -> (List Actor, Rng)
initiative k members foes party g =
  let (ms, g1) = rollAll (\(i, o) => (memberLevel i, i, Member i o)) members g
      (fs, g2) = rollAll (\j => ((stats k).speed, 100 + j, Foe j)) foes g1
      sorted = sortBy (\(a, ta, _), (b, tb, _) => compare (b, ta) (a, tb)) (ms ++ fs)
  in (map (\(_, _, actor) => actor) sorted, g2)
  where
    memberLevel : Nat -> Int
    memberLevel i = maybe 0 (\c => cast c.level) (memberAt i party)

    rollAll : (a -> (Int, Nat, Actor)) -> List a -> Rng -> (List (Int, Nat, Actor), Rng)
    rollAll f [] g = ([], g)
    rollAll f (x :: xs) g =
      let (base, tie, actor) = f x
          (d6, g') = roll (MkDice 1 6 0) g
          (rest, g'') = rollAll f xs g'
      in ((base + d6, tie, actor) :: rest, g'')

outcomeOf : List Character -> List Int -> Outcome
outcomeOf party foes =
  if null (livingFoes foes) then Won
  else if null (livingIndices party) then Lost
  else Ongoing

parryingOf : List (Nat, Order) -> List Nat
parryingOf [] = []
parryingOf ((i, Parry) :: rest) = i :: parryingOf rest
parryingOf (_ :: rest) = parryingOf rest

runRound : List (Nat, Order) -> List Character -> Battle -> Rng -> List Note
        -> (List Character, Battle, Rng, List Note, Outcome)
runRound members party b g pre =
  let (actors, g1) = initiative b.kind members (livingFoes b.foes) party g
      parrying = parryingOf members
      st : RoundState = foldl (act b.kind) (MkRound party b.foes g1 pre parrying) actors
      outcome = outcomeOf st.crew st.foeHp
      notes = if outcome == Lost then st.log ++ [Wiped] else st.log
  in (st.crew, { foes := st.foeHp, orders := [], round $= S } b, st.gen, notes, outcome)

||| Resolve a round once every living member has an order.
export
fightRound : List Character -> Battle -> Rng -> (List Character, Battle, Rng, List Note, Outcome)
fightRound party b g = runRound (zip (livingIndices party) b.orders) party b g []

||| Try to run: two chances in three.  On a failure the monsters get a round
||| to themselves.
export
fleeRound : List Character -> Battle -> Rng -> (List Character, Battle, Rng, List Note, Outcome)
fleeRound party b g =
  let (ok, g1) = chance 2 3 g
  in if ok
        then (party, b, g1, [Escaped], Fled)
        else runRound [] party b g1 [NoEscape]

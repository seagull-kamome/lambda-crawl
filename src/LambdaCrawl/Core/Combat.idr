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
import LambdaCrawl.Core.Spell

%default total

||| An order for one member.  `Cast` names the spell and, for a spell aimed
||| at one ally, that ally's index in the party.
public export
data Order = Fight | Parry | Cast Spell (Maybe Nat)

public export
Eq Order where
  Fight == Fight = True
  Parry == Parry = True
  Cast s t == Cast s' t' = s == s' && t == t'
  _ == _ = False

public export
Show Order where
  show Fight = "Fight"
  show Parry = "Parry"
  show (Cast s t) = "Cast " ++ show s ++ " " ++ show t

public export
record Battle where
  constructor MkBattle
  kind : MonsterKind
  ||| The HP of each monster of the group; 0 or less is dead.
  foes : List Int
  ||| Orders so far, one per living member in party order.
  orders : List Order
  round : Nat
  ||| AC bonuses that last until the battle ends, by member.
  wards : List (Nat, Int)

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
  in (MkBattle k hps [] 1 [], g2)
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
canOrder party i (Cast s t) =
  case memberAt i party of
    Just c => elem s (knownSpells c.cls c.level) && c.sp >= spellCost s
              && (aim s /= OneAlly || maybe False (\j => maybe False alive (memberAt j party)) t)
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
  shields : List (Nat, Int)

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
      in if d20 + attackBonus c >= (stats k).ac
            then let (dmg, g2) = roll (damageDice c) g1
                     dmg' = max 1 dmg
                 in woundFoe k j dmg' (say (Hit c.name k dmg') ({ gen := g2 } st'))
            else say (Miss c.name k) ({ gen := g1 } st')

spendSp : Nat -> Nat -> RoundState -> RoundState
spendSp i cost = { crew $= updateAt i ({ sp $= (`minus` cost) }) }

||| The AC bonus a member has from spells this battle.
export
wardOf : List (Nat, Int) -> Nat -> Int
wardOf ws i = foldl (\acc, (j, w) => if i == j then max acc w else acc) 0 ws

||| Raise a member's ward to `w`; wards do not stack.
setWard : Nat -> Int -> List (Nat, Int) -> List (Nat, Int)
setWard i w ws = (i, max w (wardOf ws i)) :: filter (\(j, _) => j /= i) ws

||| Heal member `t` by a roll of `dice`, at most up to full HP.
healMember : Dice -> Nat -> RoundState -> RoundState
healMember dice t st =
  case memberAt t st.crew of
    Nothing => st
    Just target =>
      if not (alive target) then st else
      let (amount, g) = roll dice st.gen
          healed = min amount (target.maxHp - target.hp)
          st' : RoundState = { gen := g, crew $= updateAt t ({ hp $= (+ healed) }) } st
      in say (Healed target.name healed) st'

||| A spell goes off.  The SP is spent even if the target has fallen.
castSpell : MonsterKind -> Nat -> Character -> Spell -> Maybe Nat -> RoundState -> RoundState
castSpell k i c s t st =
  if c.sp < spellCost s then st else
  let st0 = say (SpellCast c.name s) (spendSp i (spellCost s) st)
      heal = MkDice 1 8 (cast c.level)
  in case s of
       FireBolt =>
         case pickFoe st0 of
           (Nothing, st1) => st1
           (Just j, st1) => let (dmg, g) = roll (MkDice 2 6 0) st1.gen
                            in woundFoe k j dmg (say (FoeHurt k dmg) ({ gen := g } st1))
       Thunder => foldl (\acc, j => let (dmg, g) = roll (MkDice 2 6 0) acc.gen
                                    in woundFoe k j dmg (say (FoeHurt k dmg) ({ gen := g } acc)))
                        st0 (livingFoes st0.foeHp)
       IronSkin => onAlly (\j, who => say (Warded who 4) ({ shields $= setWard j 4 } st0))
       Heal => onAlly (\j, _ => healMember heal j st0)
       Prayer => say (PartyWarded 2)
                   ({ shields $= \ws => foldl (\acc, j => setWard j 2 acc) ws (livingIndices st0.crew) } st0)
       GreatHeal => foldl (\acc, j => healMember heal j acc) st0 (livingIndices st0.crew)
  where
    onAlly : (Nat -> String -> RoundState) -> RoundState
    onAlly f =
      case t >>= \j => map (\m => (j, m)) (memberAt j st.crew) of
        Just (j, m) => if alive m then f j m.name else say (Fizzled c.name) (spendSp i (spellCost s) st)
        Nothing => say (Fizzled c.name) (spendSp i (spellCost s) st)

foeAttack : MonsterKind -> RoundState -> RoundState
foeAttack k st =
  let (target, g0) = pick (frontRow st.crew) st.gen
  in case target >>= \t => map (\c => (t, c)) (memberAt t st.crew) of
       Nothing => { gen := g0 } st
       Just (t, c) =>
         let st0 = { gen := g0 } st
             ac = armourClass c + (if elem t st.parrying then 4 else 0) + wardOf st.shields t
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
        Cast s t => castSpell k i c s t st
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
      st : RoundState = foldl (act b.kind) (MkRound party b.foes g1 pre parrying b.wards) actors
      outcome = outcomeOf st.crew st.foeHp
      notes = if outcome == Lost then st.log ++ [Wiped] else st.log
  in (st.crew, { foes := st.foeHp, orders := [], round $= S, wards := st.shields } b, st.gen, notes, outcome)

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

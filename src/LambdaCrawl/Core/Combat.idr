||| Turn-based battles against one to three groups of monsters.
|||
||| The party gives one order per member able to act; when every member has
||| one, `fightRound` resolves the round.  Every actor rolls initiative
||| (members: level + 1d6, monsters: speed + 1d6) and acts from highest to
||| lowest, members first on a tie and then in party order.  An order
||| names a group; the monster within it is drawn when the actor acts,
||| from whoever is still standing, and if the whole group has fallen by
||| then any standing monster is drawn, so an attack is never wasted on a
||| corpse.
module LambdaCrawl.Core.Combat

import Data.List
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Party
import LambdaCrawl.Core.Race
import LambdaCrawl.Core.Rng
import LambdaCrawl.Core.Spell

%default total

||| An order for one member.  `Fight` names the group to attack.  `Cast`
||| names the spell and its target: for a spell aimed at one ally, that
||| ally's index in the party; for one aimed at a foe, the group (none:
||| any group).
public export
data Order = Fight Nat | Parry | Cast Spell (Maybe Nat) | UseItem Item (Maybe Nat)

public export
Eq Order where
  Fight j == Fight k = j == k
  Parry == Parry = True
  Cast s t == Cast s' t' = s == s' && t == t'
  UseItem i t == UseItem i' t' = i == i' && t == t'
  _ == _ = False

public export
Show Order where
  show (Fight j) = "Fight " ++ show j
  show Parry = "Parry"
  show (Cast s t) = "Cast " ++ show s ++ " " ++ show t
  show (UseItem i t) = "UseItem " ++ show i ++ " " ++ show t

public export
record Group where
  constructor MkGroup
  kind : MonsterKind
  ||| The HP of each monster of the group; 0 or less is dead.
  hp : List Int
  ||| The monsters asleep, by index.
  asleep : List Nat

||| What the party's spells do until the battle ends; none of them stack.
public export
record Boons where
  constructor MkBoons
  ||| The groups whose AC the weakening lowered by 3.
  hexed : List Nat
  ||| The haste: every member acts 3 earlier.
  hasted : Bool
  ||| The blessing: every member hits 2 more often.
  blessed : Bool

export
noBoons : Boons
noBoons = MkBoons [] False False

public export
record Battle where
  constructor MkBattle
  groups : List Group
  ||| Orders so far, one per living member in party order.
  orders : List Order
  round : Nat
  ||| AC bonuses that last until the battle ends, by member.
  wards : List (Nat, Int)
  boons : Boons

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

||| Indices of the groups with a monster still standing, in order; the
||| screen numbers them from 1 in this order.
export
livingGroups : List Group -> List Nat
livingGroups = go 0
  where
    go : Nat -> List Group -> List Nat
    go _ [] = []
    go i (gr :: rest) = if null (livingFoes gr.hp) then go (S i) rest else i :: go (S i) rest

||| Every standing monster as (group, index within the group).
export
standing : List Group -> List (Nat, Nat)
standing gs = concatMap (\j => maybe [] (\gr => map (\k => (j, k)) (livingFoes gr.hp)) (getAt j gs))
                        (livingGroups gs)

||| The kind of the first group still standing, whose picture is drawn.
export
frontKind : List Group -> Maybe MonsterKind
frontKind gs = head' (livingGroups gs) >>= \j => map (.kind) (getAt j gs)

||| A battle against one group for each kind.  The first group is of any
||| size its kind comes in; the others come at their smallest, so a second
||| or third group adds a few monsters, not a crowd.
||| The kinds of the groups still standing, in screen order.
export
standingKinds : List Group -> List MonsterKind
standingKinds gs = mapMaybe (\j => map (.kind) (getAt j gs)) (livingGroups gs)

export
startBattle : List MonsterKind -> Rng -> (Battle, Rng)
startBattle [] g = (MkBattle [] [] 1 [] noBoons, g)
startBattle (k :: ks) g =
  let st = stats k
      (extra, g1) = uniform (S (st.maxCount `minus` st.minCount)) g
      (first, g2) = rollGroup k (st.minCount + extra) g1
      (rest, g3) = rollGroups ks g2
  in (MkBattle (first :: rest) [] 1 [] noBoons, g3)
  where
    rollAll : Nat -> Dice -> Rng -> (List Int, Rng)
    rollAll Z _ g = ([], g)
    rollAll (S n) d g =
      let (h, g') = roll d g
          (rest, g'') = rollAll n d g'
      in (max 1 h :: rest, g'')

    rollGroup : MonsterKind -> Nat -> Rng -> (Group, Rng)
    rollGroup k n g = let (hps, g') = rollAll n (stats k).hitDice g in (MkGroup k hps [], g')

    rollGroups : List MonsterKind -> Rng -> (List Group, Rng)
    rollGroups [] g = ([], g)
    rollGroups (k :: rest) g =
      let (gr, g1) = rollGroup k (stats k).minCount g
          (more, g2) = rollGroups rest g1
      in (gr :: more, g2)

||| The member whose order is asked for next, while orders are missing.
export
chooser : List Character -> Battle -> Maybe Nat
chooser party b = memberAt (length b.orders) (orderIndices party)

||| The items that can be used in battle.
export
battleItem : Item -> Bool
battleItem Potion = True
battleItem Antidote = True
battleItem Herb = True
battleItem ManaPotion = True
battleItem Restorative = True
battleItem Elixir = True
battleItem FireFlask = True
battleItem SmokeBall = True
battleItem GoldNeedle = True
battleItem _ = False

||| Whom an item is used on: a member, a group, or nobody (the smoke ball).
export
itemAim : Item -> Aim
itemAim FireFlask = OneFoe
itemAim SmokeBall = AllFoes
itemAim _ = OneAlly

||| Whether member `i` may take this order now.
export
canOrder : List Character -> Nat -> Order -> Bool
canOrder party i (Fight _) = elem i (frontRow party)
canOrder party i Parry = True
canOrder party i (Cast s t) =
  case memberAt i party of
    Just c => battleSpell s && not c.silenced && elem s (spellsOf c) && c.sp >= spellCost s
              && (aim s /= OneAlly || maybe False (\j => maybe False alive (memberAt j party)) t)
    Nothing => False
canOrder party i (UseItem it t) =
  battleItem it && (itemAim it /= OneAlly || maybe False (\j => maybe False alive (memberAt j party)) t)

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

||| A member with an order, or monster `k` of group `j`.
data Actor = Member Nat Order | Foe Nat Nat

record RoundState where
  constructor MkRound
  crew : List Character
  pack : List Group
  gen : Rng
  ||| Oldest first.
  log : List Note
  parrying : List Nat
  shields : List (Nat, Int)
  ||| The party's items; one goes when it is used.
  bag : List Item
  ||| A smoke ball was thrown: nobody acts any more this round.
  fled : Bool
  boons : Boons

say : Note -> RoundState -> RoundState
say n = { log $= (++ [n]) }

kindOf : Nat -> RoundState -> MonsterKind
kindOf j st = maybe Slime (.kind) (getAt j st.pack)

||| Undead, the dragon and the guardians do not sleep.
export
sleepy : MonsterKind -> Bool
sleepy Dragon = False
sleepy k = not (guardian k || undead k)

isAsleep : (Nat, Nat) -> List Group -> Bool
isAsleep (j, k) gs = maybe False (\gr => elem k gr.asleep) (getAt j gs)

||| Each monster the mist touches falls asleep two times in three.
trySleep : (List Nat, Rng) -> Nat -> (List Nat, Rng)
trySleep (acc, g) i = let (ok, g') = chance 2 3 g in (if ok then acc ++ [i] else acc, g')

lullGroup : List Nat -> Group -> Group
lullGroup ks gr = { asleep $= (++ ks) } gr

foeHp : (Nat, Nat) -> List Group -> Maybe Int
foeHp (j, k) gs = getAt j gs >>= \gr => getAt k gr.hp

hurt : Nat -> Int -> Group -> Group
hurt k dmg gr = { hp $= updateAt k (\h => h - dmg) } gr

||| Apply `dmg` to monster `k` of group `j` and note a kill.
woundFoe : (Nat, Nat) -> Int -> RoundState -> RoundState
woundFoe (j, k) dmg st =
  let foes' = updateAt j (hurt k dmg) st.pack
      st' : RoundState = { pack := foes' } st
  in if maybe False (<= 0) (foeHp (j, k) foes') then say (Slain (kindOf j st)) st' else st'

||| A standing monster of group `target`, or of any group when that one
||| has fallen or none is named.
pickFoe : Maybe Nat -> RoundState -> (Maybe (Nat, Nat), RoundState)
pickFoe target st =
  let everyone = standing st.pack
      chosen = maybe [] (\j => filter (\(j', _) => j' == j) everyone) target
      (f, g) = pick (if null chosen then everyone else chosen) st.gen
  in (f, { gen := g } st)

melee : Nat -> Character -> RoundState -> RoundState
melee j c st =
  case pickFoe (Just j) st of
    (Nothing, st') => st'
    (Just f, st') =>
      let k = kindOf (fst f) st'
          (d20, g1) = roll (MkDice 1 20 0) st'.gen
          holy = if c.wielded == Just HolyMace && undead k then 4 else 0
          ac = (stats k).ac - (if elem (fst f) st'.boons.hexed then 3 else 0)
          blessing = if st'.boons.blessed then 2 else 0
      in if d20 + attackBonus c + blessing + (if isAsleep f st'.pack then 4 else 0) >= ac
            then let (dmg, g2) = roll (damageDice c) g1
                     dmg' = max 1 (dmg + holy)
                     (deadly, g3) = if c.cls == Ninja && not (elem k [Dragon, Golem, DeathKnight] || guardian k)
                                      then chance (min 30 (2 * c.level)) 100 g2 else (False, g2)
                 in if deadly then woundFoe f 10000 (say (Critical c.name k) ({ gen := g3 } st'))
                    else woundFoe f dmg' (say (Hit c.name k dmg') ({ gen := g3 } st'))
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

||| Heal member `t` by a roll of `dice`, at most up to full HP; no dice
||| heal fully.
healMember : Maybe Dice -> Nat -> RoundState -> RoundState
healMember dice t st =
  case memberAt t st.crew of
    Nothing => st
    Just target =>
      if not (present target) then st else
      let (amount, g) = maybe (target.maxHp, st.gen) (\d => roll d st.gen) dice
          healed = min amount (target.maxHp - target.hp)
          st' : RoundState = { gen := g, crew $= updateAt t ({ hp $= (+ healed) }) } st
      in say (Healed target.name healed) st'

||| A roll of spell damage to one monster.
blastWith : Dice -> RoundState -> (Nat, Nat) -> RoundState
blastWith dice st f =
  let (dmg, g) = roll dice st.gen
  in woundFoe f dmg (say (FoeHurt (kindOf (fst f) st) dmg) ({ gen := g } st))

||| 2d6 of spell damage to one monster.
||| A spell goes off.  The SP is spent even if the target has fallen.
castSpell : Nat -> Character -> Spell -> Maybe Nat -> RoundState -> RoundState
castSpell i c s t st =
  if c.sp < spellCost s || c.silenced then st else
  let st0 = say (SpellCast c.name s) (spendSp i (spellCost s) st)
      heal = join (healDice s c.level)
      blast = blastWith (maybe (MkDice 0 6 0) id (blastDice s))
      strikeOne = case pickFoe t st0 of
                    (Nothing, st1) => st1
                    (Just f, st1) => blast st1 f
  in case s of
       FireBolt => strikeOne
       FlameLance => strikeOne
       Inferno => strikeOne
       Sleep => lull st0
       Weaken => case pickFoe t st0 of
                   (Nothing, st1) => st1
                   (Just (j, _), st1) => say (Weakened (kindOf j st1))
                                           ({ boons.hexed $= \hs => j :: filter (/= j) hs } st1)
       Haste => say PartyHasted ({ boons.hasted := True } st0)
       Bless => say PartyBlessed ({ boons.blessed := True } st0)
       Sanctuary => st0 -- never ordered: not a battle spell
       Thunder => foldl blast st0 (standing st0.pack)
       Meteor => foldl blast st0 (standing st0.pack)
       Return => st0 -- never ordered: not a battle spell
       Raise => st0 -- nor this one
       Clairvoyance => st0 -- nor this one
       Blizzard => foldl blast st0 (standing st0.pack)
       HolyLight => foldl blast st0
                      (filter (\(j, _) => undead (kindOf j st0)) (standing st0.pack))
       IronSkin => onAlly (\j, who => say (Warded who 4) ({ shields $= setWard j 4 } st0))
       Heal => onAlly (\j, _ => healMember heal j st0)
       DeepHeal => onAlly (\j, _ => healMember heal j st0)
       FullHeal => onAlly (\j, who => restore j who (healMember heal j st0))
       HealCircle => foldl (\acc, j => healMember heal j acc) st0 (livingIndices st0.crew)
       FullCircle => foldl (\acc, j => healMember heal j acc) st0 (livingIndices st0.crew)
       Prayer => say (PartyWarded 2)
                   ({ shields $= \ws => foldl (\acc, j => setWard j 2 acc) ws (livingIndices st0.crew) } st0)
       Cure => onAlly (\j, who => say (Cured who) ({ crew $= updateAt j cure } st0))
       StoneCure => onAlly (\j, who => if maybe False (.stoned) (memberAt j st0.crew)
                                         then say (Unpetrified who) ({ crew $= updateAt j ({ stoned := False }) } st0)
                                         else say (Fizzled c.name) st0)
       GreatHeal => foldl (\acc, j => healMember heal j acc) st0 (livingIndices st0.crew)
  where
    ||| The full heal also cures poison and paralysis.
    restore : Nat -> String -> RoundState -> RoundState
    restore j who st =
      case memberAt j st.crew of
        Just m => if alive m && (m.poisoned || m.paralyzed) then say (Cured who) ({ crew $= updateAt j cure } st) else st
        Nothing => st

    lull : RoundState -> RoundState
    lull st0 =
      case pickFoe t st0 of
        (Nothing, st1) => st1
        (Just (j, _), st1) =>
          let k = kindOf j st1
              awake = [ i | (j', i) <- standing st1.pack, j' == j, not (isAsleep (j, i) st1.pack) ]
              (newly, g) = if sleepy k then foldl trySleep ([], st1.gen) awake else ([], st1.gen)
              st2 : RoundState = { gen := g, pack $= updateAt j (lullGroup newly) } st1
          in say (Slept k (length newly)) st2

    onAlly : (Nat -> String -> RoundState) -> RoundState
    onAlly f =
      case t >>= \j => map (\m => (j, m)) (memberAt j st.crew) of
        Just (j, m) => if alive m then f j m.name else say (Fizzled c.name) (spendSp i (spellCost s) st)
        Nothing => say (Fizzled c.name) (spendSp i (spellCost s) st)

||| A member uses an item from the bag.  It goes only when it works: if
||| another member used the last one earlier in the round, or the member
||| it is for has fallen or no longer needs it, it stays in the bag.
useItem : Character -> Item -> Maybe Nat -> RoundState -> RoundState
useItem c it t st =
  if not (elem it st.bag) then say (ItemGone c.name it) st else
  case it of
    FireFlask =>
      case pickFoe t st of
        (Nothing, st1) => st1
        (Just (j, _), st1) => foldl (blastWith (MkDice 2 6 0)) (used st1) (filter (\(j', _) => j' == j) (standing st1.pack))
    SmokeBall => say Escaped ({ fled := True } (used st))
    _ => case t >>= \j => map (\m => (j, m)) (memberAt j st.crew) of
           Just (j, m) => if alive m && needs m then mend j m (used st) else say (Unneeded c.name it) st
           Nothing => say (Unneeded c.name it) st
  where
    dropOne : List Item -> List Item
    dropOne [] = []
    dropOne (x :: xs) = if x == it then xs else x :: dropOne xs

    used : RoundState -> RoundState
    used st = say (UsedItem c.name it) ({ bag $= dropOne } st)

    needs : Character -> Bool
    needs m =
      case it of
        Potion => m.hp < m.maxHp
        Herb => m.hp < m.maxHp
        Antidote => m.poisoned
        Restorative => m.paralyzed
        Elixir => m.hp < m.maxHp || m.poisoned || m.paralyzed
        ManaPotion => casts m && m.sp < maxSp m
        GoldNeedle => m.stoned
        _ => False

    cureWith : Nat -> String -> (Character -> Character) -> RoundState -> RoundState
    cureWith j who f st = say (Cured who) ({ crew $= updateAt j f } st)

    mend : Nat -> Character -> RoundState -> RoundState
    mend j m st =
      case it of
        Potion => healMember (Just (MkDice 2 8 0)) j st
        Herb => healMember (Just (MkDice 1 4 2)) j st
        Antidote => if m.poisoned then cureWith j m.name ({ poisoned := False }) st else st
        Restorative => if m.paralyzed then cureWith j m.name ({ paralyzed := False }) st else st
        GoldNeedle => if m.stoned then say (Unpetrified m.name) ({ crew $= updateAt j ({ stoned := False }) } st) else st
        Elixir => let st' = healMember Nothing j st
                  in if m.poisoned || m.paralyzed then cureWith j m.name cure st' else st'
        ManaPotion => let gain = min 3 (maxSp m `minus` m.sp)
                      in say (SpRestored m.name gain) ({ crew $= updateAt j ({ sp $= (+ gain) }) } st)
        _ => st

||| The harm `hurt` befalls the member unless luck turns it aside.
unlessLucky : Character -> RoundState -> RoundState -> RoundState
unlessLucky c hurt st =
  let (escaped, g) = lucky c st.gen
  in if escaped then say (Resisted c.name) ({ gen := g } st) else { gen := g } hurt

||| What a blow that lands may bring, a member's luck aside: a rat's
||| bite or a lizardman's claw poisons, a zombie's or a mummy's touch
||| paralyses, a bat's bite lulls to sleep, and a wraith's touch drains a
||| level (no luck helps there).
afflict : MonsterKind -> Nat -> RoundState -> RoundState
afflict k t st =
  case (baseKind k, memberAt t st.crew) of
    (GiantRat, Just c) => befall 4 c c.poisoned True (Poisoned c.name) ({ poisoned := True })
    (Lizardman, Just c) => befall 3 c c.poisoned True (Poisoned c.name) ({ poisoned := True })
    (Zombie, Just c) => befall 4 c c.paralyzed True (Paralyzed c.name) ({ paralyzed := True })
    (Mummy, Just c) => befall 4 c c.paralyzed True (Paralyzed c.name) ({ paralyzed := True })
    (Bat, Just c) => befall 4 c c.asleep True (FellAsleep c.name) ({ asleep := True })
    (Wraith, Just c) => befall 4 c (c.level <= 1) False (Drained c.name (c.level `minus` 1)) drain
    (TimeWraith, Just c) =>
      let (yes, g) = chance 1 3 st.gen
          st' : RoundState = { gen := g } st
          (c', ns, g') = ageBy 12 c st'.gen
          aged = foldl (flip say) (say (AgedByTouch c.name) ({ gen := g', crew $= updateAt t (const c') } st')) ns
      in if yes then unlessLucky c aged st' else st'
    _ => st
  where
    befall : Nat -> Character -> Bool -> Bool -> Note -> (Character -> Character) -> RoundState
    befall d c already luck note f =
      if already then st else
      let (yes, g) = chance 1 d st.gen
          st' : RoundState = { gen := g } st
          hurt = say note ({ crew $= updateAt t f } st')
      in if not yes then st' else if luck then unlessLucky c hurt st' else hurt

||| The members a monster can reach: the front row, statues aside.
targets : List Character -> List Nat
targets cs = filter (\i => maybe False present (memberAt i cs)) (frontRow cs)

||| An ordinary attack on the front row, its damage multiplied by `times`
||| of the member hit.  A blow that lands wakes a sleeper.
foeStrikeBy : (Character -> Int) -> MonsterKind -> RoundState -> RoundState
foeStrikeBy times k st =
  let (target, g0) = pick (targets st.crew) st.gen
  in case target >>= \t => map (\c => (t, c)) (memberAt t st.crew) of
       Nothing => { gen := g0 } st
       Just (t, c) =>
         let st0 = { gen := g0 } st
             ac = armourClass c + (if elem t st.parrying then 4 else 0) + wardOf st.shields t
             (d20, g1) = roll (MkDice 1 20 0) g0
         in if d20 + (stats k).toHit >= ac
               then let (dmg, g2) = roll (stats k).damage g1
                        dmg' = max 1 dmg * times c
                        hp' = max 0 (c.hp - dmg')
                        st1 = say (FoeHit k c.name dmg')
                                ({ gen := g2, crew $= updateAt t ({ hp := hp', asleep := False }) } st0)
                    in if hp' == 0 then say (Fallen c.name) st1 else afflict k t st1
               else say (FoeMiss k c.name) ({ gen := g1 } st0)

||| An ordinary attack on the front row, its damage times `x`.
foeStrike : Int -> MonsterKind -> RoundState -> RoundState
foeStrike x = foeStrikeBy (const x)

foeAttack : MonsterKind -> RoundState -> RoundState
foeAttack = foeStrike 1

||| A breath over the front row: each member there takes a roll of
||| `dice`, whatever the armour.  It wakes a sleeper.
breatheWith : Note -> (String -> Int -> Note) -> Dice -> RoundState -> RoundState
breatheWith first hit dice st = foldl scorch (say first st) (targets st.crew)
  where
    scorch : RoundState -> Nat -> RoundState
    scorch st i =
      case memberAt i st.crew of
        Nothing => st
        Just c =>
          let (dmg, g) = roll dice st.gen
              dmg' = max 1 dmg
              hp' = max 0 (c.hp - dmg')
              st1 = say (hit c.name dmg') ({ gen := g, crew $= updateAt i ({ hp := hp', asleep := False }) } st)
          in if hp' == 0 then say (Fallen c.name) st1 else st1

||| Fire over the front row.
breathe : MonsterKind -> Dice -> RoundState -> RoundState
breathe k = breatheWith (Breath k) Burned

||| A golem's gaze turns one member to stone, luck aside.
gaze : MonsterKind -> RoundState -> RoundState
gaze k st =
  let st0 = say (Gaze k) st
      (target, g) = pick (filter (\i => maybe False present (memberAt i st0.crew)) (livingIndices st0.crew)) st0.gen
      st1 : RoundState = { gen := g } st0
  in case target >>= \t => map (\c => (t, c)) (memberAt t st1.crew) of
       Nothing => st1
       Just (t, c) => unlessLucky c (say (Petrified c.name) ({ crew $= updateAt t ({ stoned := True, asleep := False }) } st1)) st1

||| A dark mage's mist puts each member to sleep, luck aside.
sleepMist : MonsterKind -> RoundState -> RoundState
sleepMist k st = foldl lull (say (SleepMist k) st) (livingIndices st.crew)
  where
    lull : RoundState -> Nat -> RoundState
    lull st i =
      case memberAt i st.crew of
        Just c => if not (present c) || c.asleep then st
                  else unlessLucky c (say (FellAsleep c.name) ({ crew $= updateAt i ({ asleep := True }) } st)) st
        Nothing => st

||| A dark mage's fire bolt: 2d6 to any living member, back row too.
bolt : MonsterKind -> RoundState -> RoundState
bolt k st =
  let (target, g0) = pick (livingIndices st.crew) st.gen
  in case target >>= \t => map (\c => (t, c)) (memberAt t st.crew) of
       Nothing => { gen := g0 } st
       Just (t, c) =>
         let (dmg, g1) = roll (MkDice 2 6 0) g0
             hp' = max 0 (c.hp - dmg)
             st1 = say (FoeBolt k c.name dmg) ({ gen := g1, crew $= updateAt t ({ hp := hp' }) } st)
         in if hp' == 0 then say (Fallen c.name) st1 else st1

||| `n` times in `d` the special move, otherwise an ordinary attack.  Only
||| the kinds with a special move draw for it.
orAttack : Nat -> Nat -> (RoundState -> RoundState) -> MonsterKind -> RoundState -> RoundState
orAttack n d special k st =
  let (yes, g) = chance n d st.gen
      st' : RoundState = { gen := g } st
  in if yes then special st' else foeAttack k st'

||| A dark mage silences one caster, luck aside; with none to silence it
||| throws its bolt.
silence : MonsterKind -> RoundState -> RoundState
silence k st =
  let (target, g) = pick (filter (\i => maybe False (\c => present c && casts c && not c.silenced) (memberAt i st.crew)) (livingIndices st.crew)) st.gen
      st0 : RoundState = { gen := g } st
  in case target >>= \t => map (\c => (t, c)) (memberAt t st0.crew) of
       Nothing => bolt k st0
       Just (t, c) => unlessLucky c (say (Silenced c.name) ({ crew $= updateAt t ({ silenced := True }) } st0)) st0

||| One action of the monster `k`, in the way of the kind `b` (its own, or
||| for a guardian the kind it is a greater one of).
actAs : MonsterKind -> MonsterKind -> RoundState -> RoundState
actAs Salamander k = orAttack 1 3 (breathe k (MkDice 2 4 0)) k
actAs Dragon k = orAttack 1 3 (breathe k (MkDice 2 8 0)) k
actAs FireGiant k = orAttack 1 3 (breathe k (MkDice 3 6 0)) k
actAs Yeti k = orAttack 1 3 (breatheWith (ColdBreath k) Chilled (MkDice 2 6 0)) k
actAs Golem k = orAttack 1 4 (gaze k) k
actAs DeathKnight k = orAttack 1 5 (\st => foeStrike 2 k (say (DeadlyBlow k) st)) k
actAs DarkMage k = orAttack 1 2 spell k
  where
    spell : RoundState -> RoundState
    spell st = let (n, g) = uniform 3 st.gen
                   st' : RoundState = { gen := g } st
               in case n of
                    0 => sleepMist k st'
                    1 => silence k st'
                    _ => bolt k st'
-- the succubus strikes men three times as hard, the incubus women
actAs Succubus k = foeStrikeBy (\c => if c.sex == Male then 3 else 1) k
actAs Incubus k = foeStrikeBy (\c => if c.sex == Female then 3 else 1) k
actAs _ k = foeAttack k

||| A monster's turn.  The dragon and the guardians act twice a round; the
||| second action waits for someone still standing in front.
foeTurn : MonsterKind -> RoundState -> RoundState
foeTurn k =
  if k == Dragon || guardian k
     then \st => let st1 = once st in if null (targets st1.crew) then st1 else once st1
     else once
  where
    once : RoundState -> RoundState
    once = actAs (baseKind k) k

setHp : List Int -> Group -> Group
setHp hs gr = { hp := hs } gr

||| The highest a roll of these dice can be.
diceTop : Dice -> Int
diceTop d = cast (d.count * d.sides) + d.bonus

||| At the end of a round each standing troll gets 3 HP back, up to the
||| most its dice could give it.
regrow : RoundState -> RoundState
regrow st = foldl one st (livingGroups st.pack)
  where
    one : RoundState -> Nat -> RoundState
    one st j =
      case getAt j st.pack of
        Nothing => st
        Just gr =>
          let top = diceTop (stats gr.kind).hitDice
              hp' = map (\h => if h > 0 then min top (h + 3) else h) gr.hp
          in if gr.kind /= Troll || hp' == gr.hp then st
             else say (Regenerated gr.kind) ({ pack $= updateAt j (setHp hp') } st)

act : RoundState -> Actor -> RoundState
act st (Member i o) =
  case memberAt i st.crew of
    Nothing => st
    Just c =>
      if st.fled || not (orderable c) || null (standing st.pack) then st else
      case o of
        Fight j => melee j c st
        Parry => st
        Cast s t => castSpell i c s t st
        UseItem it t => useItem c it t st
act st (Foe j k) =
  if not st.fled && maybe False (> 0) (foeHp (j, k) st.pack) && not (isAsleep (j, k) st.pack)
     && not (null (livingIndices st.crew))
     then foeTurn (kindOf j st) st
     else st

||| Initiative: (roll, tie-break, actor); members break ties first.
initiative : Bool -> List (Nat, Order) -> List Group -> List Character -> Rng -> (List Actor, Rng)
initiative hasted members groups party g =
  let (ms, g1) = rollAll (\(i, o) => (memberLevel i, i, Member i o)) members g
      (fs, g2) = rollAll (\(j, k) => (speedOf j, 100 + 100 * j + k, Foe j k)) (standing groups) g1
      sorted = sortBy (\(a, ta, _), (b, tb, _) => compare (b, ta) (a, tb)) (ms ++ fs)
  in (map (\(_, _, actor) => actor) sorted, g2)
  where
    memberLevel : Nat -> Int
    memberLevel i = maybe 0 (\c => cast c.level + modifier c.abilities.agi + (if hasted then 3 else 0)) (memberAt i party)

    speedOf : Nat -> Int
    speedOf j = maybe 0 (\gr => (stats gr.kind).speed) (getAt j groups)

    rollAll : (a -> (Int, Nat, Actor)) -> List a -> Rng -> (List (Int, Nat, Actor), Rng)
    rollAll f [] g = ([], g)
    rollAll f (x :: xs) g =
      let (base, tie, actor) = f x
          (d6, g') = roll (MkDice 1 6 0) g
          (rest, g'') = rollAll f xs g'
      in ((base + d6, tie, actor) :: rest, g'')

outcomeOf : List Character -> List Group -> Outcome
outcomeOf party groups =
  if null (standing groups) then Won
  else if null (actingIndices party) then Lost
  else Ongoing

parryingOf : List (Nat, Order) -> List Nat
parryingOf [] = []
parryingOf ((i, Parry) :: rest) = i :: parryingOf rest
parryingOf (_ :: rest) = parryingOf rest

||| At the end of a round each sleeper wakes one time in three; the dead
||| are forgotten.
wakeUp : List Group -> Rng -> (List Group, Rng)
wakeUp [] g = ([], g)
wakeUp (gr :: rest) g =
  let (still, g1) = foldl stay ([], g) gr.asleep
      (more, g2) = wakeUp rest g1
  in (keep still gr :: more, g2)
  where
    stay : (List Nat, Rng) -> Nat -> (List Nat, Rng)
    stay (acc, g) k = let (wakes, g') = chance 1 3 g in (if wakes then acc else acc ++ [k], g')

    keep : List Nat -> Group -> Group
    keep ks gr = { asleep := filter (\k => maybe False (> 0) (getAt k gr.hp)) ks } gr

||| At the end of a round each sleeping member wakes one time in two.
rouse : RoundState -> RoundState
rouse st = foldl wake st (livingIndices st.crew)
  where
    wake : RoundState -> Nat -> RoundState
    wake st i =
      case memberAt i st.crew of
        Just c => if not c.asleep then st else
                  let (yes, g) = chance 1 2 st.gen
                  in if yes then { gen := g, crew $= updateAt i ({ asleep := False }) } st else { gen := g } st
        Nothing => st

runRound : List Item -> List (Nat, Order) -> List Character -> Battle -> Rng -> List Note
        -> (List Character, Battle, Rng, List Note, Outcome, List Item)
runRound bag members party b g pre =
  let (actors, g1) = initiative b.boons.hasted members b.groups party g
      parrying = parryingOf members
      st0 : RoundState = regrow (foldl act (MkRound party b.groups g1 pre parrying b.wards bag False b.boons) actors)
      st = rouse st0
      outcome = if st.fled then Fled else outcomeOf st.crew st.pack
      notes = if outcome == Lost then st.log ++ [Wiped] else st.log
      (groups', g2) = wakeUp st.pack st.gen
  in (map poisonTick st.crew, { groups := groups', orders := [], round $= S, wards := st.shields, boons := st.boons } b, g2, notes, outcome, st.bag)

||| Resolve a round once every living member has an order, with the
||| party's items; the items left come back last.
export
fightRoundWith : List Item -> List Character -> Battle -> Rng -> (List Character, Battle, Rng, List Note, Outcome, List Item)
fightRoundWith bag party b g = runRound bag (zip (orderIndices party) b.orders) party b g []

||| Resolve a round once every living member has an order.
export
fightRound : List Character -> Battle -> Rng -> (List Character, Battle, Rng, List Note, Outcome)
fightRound party b g = let (p, b', g', ns, o, _) = fightRoundWith [] party b g in (p, b', g', ns, o)

||| Try to run: two chances in three.  On a failure the monsters get a round
||| to themselves.
export
fleeRound : List Character -> Battle -> Rng -> (List Character, Battle, Rng, List Note, Outcome)
fleeRound party b g =
  let (ok, g1) = chance 2 3 g
  in if ok
        then (party, b, g1, [Escaped], Fled)
        else let (p, b', g', ns, o, _) = runRound [] [] party b g1 [NoEscape] in (p, b', g', ns, o)

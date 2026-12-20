||| The party: classes, characters, experience and levels.
module LambdaCrawl.Core.Party

import Data.List
import Data.String
import public LambdaCrawl.Core.Class
import public LambdaCrawl.Core.Race
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Rng
import LambdaCrawl.Core.Spell

%default total

public export
record Character where
  constructor MkCharacter
  name : String
  cls : Class
  level : Nat
  hp : Int
  maxHp : Int
  sp : Nat
  xp : Nat
  wielded : Maybe GearKind
  worn : Maybe GearKind
  shield : Maybe GearKind
  helm : Maybe GearKind
  ||| Poison takes 1 HP a step and a round, never the last one.
  poisoned : Bool
  ||| A paralysed member takes no orders until cured.
  paralyzed : Bool
  race : Race
  abilities : Abilities
  ||| Spells kept from the classes this member had before.
  learned : List Spell
  ||| Asleep and silenced last only for the battle; stone until cured.
  asleep : Bool
  silenced : Bool
  stoned : Bool
  sex : Sex
  ||| The age in months.
  age : Nat
  ||| Taken by old age: no temple or spell brings the member back.
  expired : Bool

public export
alive : Character -> Bool
alive c = c.hp > 0

export
baseAc : Class -> Int
baseAc Fighter = 14
baseAc Thief = 12
baseAc Priest = 13
baseAc Mage = 10
baseAc Samurai = 14
baseAc Lord = 14
baseAc Ninja = 12
baseAc Bishop = 11

export
toHit : Character -> Int
toHit c = cast c.level + bonus c.cls
  where
    bonus : Class -> Int
    bonus Fighter = 2
    bonus Thief = 1
    bonus Priest = 1
    bonus Mage = 0
    bonus Samurai = 2
    bonus Lord = 2
    bonus Ninja = 2
    bonus Bishop = 0

export
weapon : Class -> Dice
weapon Fighter = MkDice 1 8 1
weapon Thief = MkDice 1 6 0
weapon Priest = MkDice 1 6 0
weapon Mage = MkDice 1 4 0
weapon Samurai = MkDice 1 8 1
weapon Lord = MkDice 1 8 1
weapon Ninja = MkDice 1 8 0
weapon Bishop = MkDice 1 4 0

export
hpDie : Class -> Dice
hpDie Fighter = MkDice 1 10 0
hpDie Thief = MkDice 1 6 0
hpDie Priest = MkDice 1 8 0
hpDie Mage = MkDice 1 4 0
hpDie Samurai = MkDice 1 8 0
hpDie Lord = MkDice 1 8 0
hpDie Ninja = MkDice 1 6 0
hpDie Bishop = MkDice 1 6 0

export
||| The highest step of a school of spells (`Mage` or `Priest`) that a
||| member of this class and level reaches.
reach : Class -> Nat -> Class -> Nat
reach Mage l Mage = l
reach Priest l Priest = l
reach Samurai l Mage = l `minus` 3
reach Lord l Priest = l `minus` 3
reach Bishop l _ = cast ((the Integer (cast l) + 1) `div` 2)
reach _ _ _ = 0

||| The spells a member knows, in menu order: those the class and level
||| reach, and those kept from before.
export
spellsOf : Character -> List Spell
spellsOf c = filter (\s => elem s c.learned || spellLevel s <= reach c.cls c.level (spellClass s)) allSpells

||| Whether the member knows any spell.
export
casts : Character -> Bool
casts c = not (null (spellsOf c))

export
maxSp : Character -> Nat
maxSp c =
  let schools = filter (\k => reach c.cls c.level k > 0 || any (\s => spellClass s == k) c.learned) [Mage, Priest]
  in if null schools then 0 else
     let steps = foldr max 0 (map (reach c.cls c.level) schools ++ map spellLevel c.learned)
         wits = foldr max 3 (map (\k => if k == Mage then c.abilities.iq else c.abilities.piety) schools)
     in cast (max 1 (cast (S steps) + modifier wits)) + maybe 0 spBonus c.wielded

||| Total experience needed to reach level `n + 1`.
export
nextLevelAt : Nat -> Nat
nextLevelAt 1 = 60
nextLevelAt 2 = 150
nextLevelAt 3 = 300
nextLevelAt 4 = 550
nextLevelAt 5 = 900
nextLevelAt 6 = 1400
nextLevelAt 7 = 2000
nextLevelAt n = 2000 + 700 * (n `minus` 7)

||| A character with nothing equipped.
export
plainCharacter : String -> Class -> (level : Nat) -> (hp, maxHp : Int) -> (sp, xp : Nat) -> Character
plainCharacter n c l hp m sp xp = MkCharacter n c l hp m sp xp Nothing Nothing Nothing Nothing False False Human (standard c) [] False False False Male (12 * startAge Human) False

||| The first class whose gear a class shares.
kin : Class -> Class
kin Samurai = Fighter
kin Lord = Fighter
kin Ninja = Thief
kin Bishop = Priest
kin c = c

baseUse : Class -> GearKind -> Bool
baseUse _ Dagger = True
baseUse c Mace = c == Fighter || c == Priest
baseUse c Sword = c == Fighter || c == Thief
baseUse c Leather = c /= Mage
baseUse c ChainMail = c == Fighter || c == Priest
baseUse _ Cloak = True
baseUse c FlameSword = c == Fighter || c == Thief
baseUse c HolyMace = c == Fighter || c == Priest
baseUse c Mithril = c /= Mage
baseUse c CoralMail = c /= Mage
baseUse c RuneBlade = c == Fighter
baseUse c SmallShield = c /= Mage
baseUse c LargeShield = c == Fighter || c == Priest
baseUse c MirrorShield = c == Fighter || c == Priest
baseUse _ LeatherCap = True
baseUse c IronHelm = c /= Mage
baseUse c MithrilHelm = c /= Mage
baseUse c OakStaff = c == Mage || c == Priest
baseUse c MageStaff = c == Mage || c == Priest
baseUse c ThiefDagger = c == Thief
baseUse _ Katana = False
baseUse _ LordPlate = False
baseUse _ Shuriken = False
baseUse _ CursedBlade = True
baseUse _ CursedMail = True

||| Which classes may use a piece of gear: the new classes use what their
||| kin uses, and each has its own piece.
export
canUse : Class -> GearKind -> Bool
canUse c Katana = c == Samurai
canUse c LordPlate = c == Lord
canUse c Shuriken = c == Ninja
canUse c k = baseUse (kin c) k

||| Armour class with the armour worn.
export
armourClass : Character -> Int
armourClass c = baseAc c.cls + modifier c.abilities.agi + sum (map (maybe 0 acBonus) [c.worn, c.shield, c.helm])
                + (if c.cls == Ninja && c.worn == Nothing then the Int (cast c.level) `div` 2 else 0)

||| The to-hit bonus with the weapon wielded.
export
attackBonus : Character -> Int
attackBonus c = toHit c + modifier c.abilities.str + maybe 0 hitBonus c.wielded

||| The damage of a blow with the weapon wielded.
export
damageDice : Character -> Dice
damageDice c = { bonus $= (+ (modifier c.abilities.str + maybe 0 damageBonus c.wielded)) } (weapon c.cls)

mkCharacter : String -> Class -> Int -> Character
mkCharacter n c hp = let ch = plainCharacter n c 1 hp hp 0 0 in { sp := maxSp ch } ch

||| A new character's HP, by class.
export
startHp : Class -> Int
startHp Fighter = 11
startHp Thief = 7
startHp Priest = 8
startHp Mage = 5
startHp Samurai = 10
startHp Lord = 10
startHp Ninja = 7
startHp Bishop = 6

||| A new level 1 character of this race and these abilities.
export
recruitAs : String -> Race -> Abilities -> Class -> Character
recruitAs n r a c =
  let hp = max 1 (startHp c + modifier a.vit)
      ch = { race := r, abilities := a, age := 12 * startAge r } (plainCharacter n c 1 hp hp 0 0)
  in { sp := maxSp ch } ch

||| A new level 1 human with the class's standard abilities.
export
recruit : String -> Class -> Character
recruit n c = recruitAs n Human (standard c) c

||| Luck may turn harm aside: a member with a positive luck modifier `m`
||| escapes `m` times in 6.  Nobody else draws for it.
export
lucky : Character -> Rng -> (Bool, Rng)
lucky c g =
  let m = modifier c.abilities.luck
  in if m > 0 then chance (cast m) 6 g else (False, g)

||| A name the save and the party panel can hold: 1 to 6 characters, no
||| `|` (the save's separator), no control characters (C0, DEL or C1),
||| and no spaces at either end.  The width on screen (6 columns) is
||| checked where the name is typed.
export
goodName : String -> Bool
goodName n =
  let cs = unpack n
  in not (null cs) && length cs <= 6 && all (\c => c /= '|' && ord c >= 32 && (ord c < 127 || ord c > 159)) cs && trim n == n

||| The fixed starting party; the first three stand in front.
export
startingParty : (names : List String) -> List Character
startingParty names =
  zipWith (\n, (c, hp, x) => { sex := x } (mkCharacter n c hp)) (names ++ replicate 6 "?")
    [(Fighter, 12, Male), (Fighter, 11, Female), (Priest, 9, Male), (Thief, 7, Female), (Priest, 8, Female), (Mage, 5, Male)]

||| Indices of the living members, in party order.
export
livingIndices : List Character -> List Nat
livingIndices = go 0
  where
    go : Nat -> List Character -> List Nat
    go _ [] = []
    go i (c :: cs) = if alive c then i :: go (S i) cs else go (S i) cs

||| Alive and not turned to stone: there to be healed and to share the
||| experience.
export
present : Character -> Bool
present c = alive c && not c.stoned

||| Present and not paralysed: still in the fight.  When nobody is, the
||| party is wiped out.
export
canAct : Character -> Bool
canAct c = present c && not c.paralyzed

||| Able to act and awake: given an order this round.
export
orderable : Character -> Bool
orderable c = canAct c && not c.asleep

||| Indices of the members who take orders, in party order.
export
orderIndices : List Character -> List Nat
orderIndices = go 0
  where
    go : Nat -> List Character -> List Nat
    go _ [] = []
    go i (c :: cs) = if orderable c then i :: go (S i) cs else go (S i) cs

||| Indices of the members who can act, in party order.
export
actingIndices : List Character -> List Nat
actingIndices = go 0
  where
    go : Nat -> List Character -> List Nat
    go _ [] = []
    go i (c :: cs) = if canAct c then i :: go (S i) cs else go (S i) cs

||| One step or round of poison: 1 HP, but never the last one.
export
poisonTick : Character -> Character
poisonTick c = if present c && c.poisoned then { hp := max 1 (c.hp - 1) } c else c

||| Rid a member of poison and paralysis.
export
cure : Character -> Character
cure c = { poisoned := False, paralyzed := False } c

||| The first three living members: the ones who fight and are fought.
export
frontRow : List Character -> List Nat
frontRow = take 3 . go 0
  where
    -- the first three present: statues and the dead leave their place
    go : Nat -> List Character -> List Nat
    go _ [] = []
    go i (c :: cs) = if present c then i :: go (S i) cs else go (S i) cs

||| The elements at `i` and `j` change places; out of range, nothing moves.
export
swapAt : Nat -> Nat -> List e -> List e
swapAt i j xs = case (getAt i xs, getAt j xs) of
    (Just x, Just y) => go 0 x y xs
    _ => xs
  where
    go : Nat -> e -> e -> List e -> List e
    go _ _ _ [] = []
    go k x y (z :: zs) = (if k == i then y else if k == j then x else z) :: go (S k) x y zs

||| Change the member at index `i`.
export
updateAt : Nat -> (a -> a) -> List a -> List a
updateAt _ _ [] = []
updateAt Z f (x :: xs) = f x :: xs
updateAt (S k) f (x :: xs) = x :: updateAt k f xs

export
memberAt : Nat -> List a -> Maybe a
memberAt _ [] = Nothing
memberAt Z (x :: _) = Just x
memberAt (S k) (_ :: xs) = memberAt k xs

||| The age in whole years.
export
years : Character -> Nat
years c = cast (the Integer (cast c.age) `div` 12)
||| `months` pass for a member.  Past the race's old age each birthday may
||| take a point from each ability (one time in 3, down to 3); past its
||| lifespan each birthday may be the last (one time in 2), and old age
||| lets nobody back.  The dead do not grow older.
export
ageBy : Nat -> Character -> Rng -> (Character, List Note, Rng)
ageBy months c g =
  if not (alive c) then (c, [], g) else
  let c1 = { age $= (+ months) } c
  in birthdays (years c1 `minus` years c) (S (years c)) c1 [] g
  where
    decline : Character -> Rng -> (Character, List Note, Rng)
    decline c g = foldl down (c, [], g) [0 .. 5]
      where
        down : (Character, List Note, Rng) -> Nat -> (Character, List Note, Rng)
        down (c, ns, g) n =
          let (yes, g') = chance 1 3 g
          in if yes && maybe False (> 3) (getAt n (abilityList c.abilities))
                then ({ abilities $= lower n } c, ns ++ [Withered c.name n], g')
                else (c, ns, g')

    birthdays : Nat -> Nat -> Character -> List Note -> Rng -> (Character, List Note, Rng)
    birthdays Z _ c ns g = (c, ns, g)
    birthdays (S k) y c ns g =
      if not (alive c) then (c, ns, g) else
      let (c2, ns2, g2) = if y > oldAge c.race then decline c g else (c, [], g)
          (dies, g3) = if y > lifespan c.race then chance 1 2 g2 else (False, g2)
          c3 = if dies then { hp := 0, expired := True } c2 else c2
      in birthdays k (S y) c3 (ns ++ ns2 ++ (if dies then [DiedOfAge c.name] else [])) g3

||| Add experience and take every level it pays for.  A level is gained at
||| most once per point of experience, which bounds the loop.  Each level
||| is half a year older, and old age may come with it.
export
gainXp : Nat -> Character -> Rng -> (Character, List Note, Rng)
gainXp amount c g =
  let (c1, ns1, g1) = levelUps (S (c.xp + amount)) ({ xp $= (+ amount) } c) [] g
      (c2, ns2, g2) = ageBy (6 * (c1.level `minus` c.level)) c1 g1
  in (c2, ns1 ++ ns2, g2)
  where
    ||| Each ability below 18 goes up by 1 one time in 5.
    grow : Character -> Rng -> (Character, List Nat, Rng)
    grow c g = foldl up (c, [], g) [0 .. 5]
      where
        up : (Character, List Nat, Rng) -> Nat -> (Character, List Nat, Rng)
        up (c, ns, g) n =
          let (yes, g') = chance 1 5 g
          in if yes && maybe False (< abilityMax) (getAt n (abilityList c.abilities))
                then ({ abilities $= raise n } c, ns ++ [n], g')
                else (c, ns, g')

    levelUps : Nat -> Character -> List Note -> Rng -> (Character, List Note, Rng)
    levelUps Z ch ns g = (ch, ns, g)
    levelUps (S fuel) ch ns g =
      if ch.xp < nextLevelAt ch.level
         then (ch, ns, g)
         else let (roll', g') = roll (hpDie ch.cls) g
                  gain = max 1 (roll' + modifier ch.abilities.vit)
                  ch' = { level $= S, maxHp $= (+ gain), hp $= (+ gain) } ch
                  ch'' = { sp $= (+ (maxSp ch' `minus` maxSp ch)) } ch'
                  (ch3, grown, g'') = grow ch'' g'
              in levelUps fuel ch3 (ns ++ LevelUp ch3.name ch3.level :: map (Grew ch3.name) grown) g''


||| Back from the dead with 1 HP, free of poison and paralysis.
export
revive : Character -> Character
revive c = { hp := 1, poisoned := False, paralyzed := False, stoned := False } c

||| A tenth of the HP, at least 1: what a night in the open heals or,
||| with poison, costs.
export
campShare : Character -> Int
campShare c = max 1 (c.maxHp `div` 10)

||| A night in the open: a living member who can act gets all SP back and
||| a tenth of the HP, or loses a tenth when poisoned (never below 1 HP).
||| The paralysed and the dead are as they were.
export
camp : Character -> Character
camp c =
  if not (canAct c) then c else
  let hp' = if c.poisoned then max 1 (c.hp - campShare c) else min c.maxHp (c.hp + campShare c)
  in { hp := hp', sp := maxSp c } c

||| A night at the inn: living members recover all SP and `q` quarters of
||| their most HP (at least 1), and lose their poison if `cure`; the dead stay dead and
||| paralysis needs the temple.
export
restFor : Nat -> Bool -> Character -> Character
restFor q cure c =
  if not (present c) then c else
  { hp := min c.maxHp (c.hp + (if q == 0 then 0 else max 1 ((c.maxHp * cast q) `div` 4))), sp := maxSp c
  , poisoned := c.poisoned && not cure } c

||| The living member who lacks the most HP; `Nothing` if nobody is hurt.
export
mostWounded : List Character -> Maybe Nat
mostWounded cs = go 0 Nothing 0 cs
  where
    go : Nat -> Maybe Nat -> Int -> List Character -> Maybe Nat
    go _ best _ [] = best
    go i best lack (c :: rest) =
      let l = c.maxHp - c.hp
      in if present c && l > lack then go (S i) (Just i) l rest else go (S i) best lack rest

||| The first living thief or ninja, who spots traps and disarms chests.
export
livingThief : List Character -> Maybe Nat
livingThief cs = go 0 cs
  where
    go : Nat -> List Character -> Maybe Nat
    go _ [] = Nothing
    go i (c :: rest) = if present c && (c.cls == Thief || c.cls == Ninja) then Just i else go (S i) rest

||| Take `dmg` HP from member `i`; returns the new party and whether the
||| member fell.
export
hurt : Nat -> Int -> List Character -> (List Character, Bool)
hurt i dmg cs =
  case memberAt i cs of
    Nothing => (cs, False)
    Just c => let hp' = max 0 (c.hp - dmg)
              in (updateAt i ({ hp := hp' }) cs, c.hp > 0 && hp' == 0)

||| What a member has in a slot.
export
gearIn : Slot -> Character -> Maybe GearKind
gearIn Hand c = c.wielded
gearIn Body c = c.worn
gearIn Arm c = c.shield
gearIn Head c = c.helm

||| Put a piece (or nothing) in a slot; SP above the new most is lost.
export
setGear : Slot -> Maybe GearKind -> Character -> Character
setGear s k c =
  let c' = case s of
             Hand => { wielded := k } c
             Body => { worn := k } c
             Arm => { shield := k } c
             Head => { helm := k } c
  in { sp := min c'.sp (maxSp c') } c'

||| A member who takes up class `k`: the spells known so far are kept, the
||| level and experience start again, and the gear the new class cannot use
||| comes off (returned), unless it is cursed.
export
changeClass : Class -> Character -> (Character, List GearKind)
changeClass k c =
  let c1 = { cls := k, level := 1, xp := 0, learned := spellsOf c } c
      off = filter (\s => maybe False (\g => not (canUse k g) && not (cursed g)) (gearIn s c1)) allSlots
      c2 = foldl (\ch, s => setGear s Nothing ch) c1 off
  in ({ sp := min c2.sp (maxSp c2) } c2, mapMaybe (\s => gearIn s c1) off)

||| A level drained away: the HP that level gave on average go, the
||| experience falls to the least of the level below, and SP above the new
||| most are lost.  Level 1 has nothing to lose.
export
drain : Character -> Character
drain c =
  case c.level of
    S (S l) =>
      let d = hpDie c.cls
          avg = cast (d.count * ((d.sides + 1) `half` 2)) + d.bonus
          lost = max 1 (avg + modifier c.abilities.vit)
          m = max 1 (c.maxHp - lost)
          c' = { level := S l, xp := (if l == 0 then 0 else nextLevelAt l), maxHp := m, hp := min c.hp m } c
      in { sp := min c'.sp (maxSp c') } c'
    _ => c
  where
    half : Nat -> Nat -> Nat
    half a b = cast (the Integer (cast a) `div` cast b)

||| A successor's abilities: the race's own, plus three quarters of how far
||| the parent's stood above (or below) them, within 3 to 18, and never
||| short of what the parent's class asks.
export
heirAbilities : Character -> Abilities
heirAbilities c =
  maybe (raceBase c.race) id
    (fromList (zipWith3 (\b, p, r => max r (max 3 (min abilityMax (b + (3 * (p - b)) `div` 4))))
                        (abilityList (raceBase c.race)) (abilityList c.abilities) (abilityList (requirement c.cls))))

||| The successor of member `c`, of sex `x` and class `k`: level 1, the
||| race's starting age, and the spells of the parent up to the third step.
export
heirOf : Character -> String -> Sex -> Class -> Character
heirOf c n x k = { sex := x, learned := filter (\s => spellLevel s <= 3) (spellsOf c) } (recruitAs n c.race (heirAbilities c) k)

||| Past the race's old age: free to retire.
export
canRetire : Character -> Bool
canRetire c = years c >= oldAge c.race

||| Younger by `months`, but never below the race's starting age.
export
younger : Nat -> Character -> Character
younger months c = { age := max (12 * startAge c.race) (c.age `minus` months) } c

||| The balance table: how hard the monsters of each place are for a party
||| of each level, fought with simple orders many times over.
|||
|||   lambda-crawl-balance [BATTLES]
|||
||| For each place (every dungeon floor and every zone of the world map),
||| each party level and each set of gear, it fights BATTLES battles (300
||| by default), each from full HP, and prints one line: how often the party
||| wins, how many members fall, how much of the party's HP a battle takes,
||| and the experience and gold a battle brings.  It goes through the real
||| `step`, so the battle rules, the reward and the level-ups are the game's.
module Balance

import Data.List
import Data.Maybe
import Data.String
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Maps
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Party
import LambdaCrawl.Core.Race
import LambdaCrawl.Core.Rng
import LambdaCrawl.Core.Spell
import System

%default covering

||| The gear a party has: none (a new game), what Linden's shop sells, and
||| the best of the shops in the other towns.
data Kit = Bare | Linden1 | Shops

Show Kit where
  show Bare = "bare"
  show Linden1 = "linden"
  show Shops = "shops"

kitFor : Kit -> Class -> (Maybe GearKind, Maybe GearKind, Maybe GearKind, Maybe GearKind)
kitFor Bare _ = (Nothing, Nothing, Nothing, Nothing)
kitFor Linden1 Fighter = (Just Sword, Just ChainMail, Just SmallShield, Just LeatherCap)
kitFor Linden1 Priest = (Just Mace, Just ChainMail, Just SmallShield, Just LeatherCap)
kitFor Linden1 Thief = (Just Sword, Just Leather, Just SmallShield, Just LeatherCap)
kitFor Linden1 Mage = (Just OakStaff, Nothing, Nothing, Just LeatherCap)
kitFor Linden1 _ = (Nothing, Nothing, Nothing, Nothing)
kitFor Shops Fighter = (Just FlameSword, Just Mithril, Just LargeShield, Just IronHelm)
kitFor Shops Priest = (Just HolyMace, Just Mithril, Just LargeShield, Just IronHelm)
kitFor Shops Thief = (Just ThiefDagger, Just Mithril, Just SmallShield, Just IronHelm)
kitFor Shops Mage = (Just MageStaff, Nothing, Nothing, Just LeatherCap)
kitFor Shops _ = (Nothing, Nothing, Nothing, Nothing)

||| What the kit costs the party, in gold.
kitCost : Kit -> Nat
kitCost k = sum (map cost [Fighter, Fighter, Priest, Thief, Priest, Mage])
  where
    cost : Class -> Nat
    cost c = let (a, b, s, h) = kitFor k c in sum (map (maybe 0 gearPrice) [a, b, s, h])

dress : Kit -> Character -> Character
dress k c = let (a, b, s, h) = kitFor k c.cls in { wielded := a, worn := b, shield := s, helm := h } c

||| The starting party raised to `lv` (experience just enough), dressed.
partyAt : Nat -> Kit -> Rng -> (List Character, Rng)
partyAt lv k r =
  let ps = startingParty ["A", "B", "C", "D", "E", "F"]
  in foldl raise ([], r) ps
  where
    raise : (List Character, Rng) -> Character -> (List Character, Rng)
    raise (acc, r) c =
      let need = if lv <= 1 then 0 else nextLevelAt (lv `minus` 1)
          (c', _, r') = gainXp need c r
      in (acc ++ [dress k ({ age := c.age } c')], r')

||| Everyone back to full, alive and well.
refresh : Character -> Character
refresh c = { hp := c.maxHp, sp := maxSp c, poisoned := False, paralyzed := False
            , asleep := False, silenced := False, stoned := False } c

damaging : List Spell
damaging = [Meteor, Blizzard, Thunder, HolyLight, Inferno, FlameLance, FireBolt]

healing : List Spell
healing = [FullHeal, DeepHeal, Heal]

||| The order a plain player gives: a priest heals a member below half HP,
||| a caster with a damaging spell casts it (at all foes if it can), the
||| front row fights the first group standing, the rest parry.
orderFor : List Character -> Battle -> Nat -> Order
orderFor party b i =
  let foe = fromMaybe 0 (head' (livingGroups b.groups))
      c = memberAt i party
      known = maybe [] spellsOf c
      ok = \o => canOrder party i o
      hurt = mostWounded party
      low = case hurt >>= \j => memberAt j party of
              Just m => m.hp * 2 < m.maxHp
              Nothing => False
      heals = if low then mapMaybe (\s => let o = Cast s hurt in if elem s known && ok o then Just o else Nothing) healing else []
      blasts = mapMaybe (\s => let o = Cast s (Just foe) in if elem s known && ok o then Just o else Nothing) damaging
      fights = if ok (Fight foe) then [Fight foe] else []
  in fromMaybe Parry (head' (heals ++ fights ++ blasts))

||| One battle from the game as it is, fought to its end.
fightOut : Nat -> Game -> Game
fightOut Z g = g
fightOut (S k) g =
  case g.mode of
    Fighting b => case chooser g.party b of
                    Just i => fightOut k (step (Give (orderFor g.party b i)) g)
                    Nothing => g
    _ => g

||| The kinds of an encounter, as `maybeEncounter` draws them.
encounter : List MonsterKind -> Rng -> (List MonsterKind, Rng)
encounter table g1 =
  let (k1, g2) = pick table g1
      first = fromMaybe Slime k1
      (two, g3) = chance 1 3 g2
      (three, g4) = chance 1 3 g3
      (k2, g5) = pick (filter (/= first) table) g4
      (k3, g6) = pick (filter (\k => k /= first && Just k /= k2) table) g5
      extra = if two then toList k2 ++ (if three then toList k3 else []) else []
  in (first :: extra, g6)

record Sum where
  constructor MkSum
  battles, wins, losses, fallen : Nat
  hpLost, hpMax : Integer
  xp, gold : Nat

zero : Sum
zero = MkSum 0 0 0 0 0 0 0 0

||| One battle with a fresh party; the sums grow by what it cost and paid.
once : List MonsterKind -> List Character -> (Sum, Game) -> (Sum, Game)
once table party (s, g) =
  let (kinds, r1) = encounter table g.rng
      (b, r2) = startBattle kinds r1
      fresh = map refresh party
      g0 = { party := fresh, gold := 0, mode := Fighting b, rng := r2 } g
      g1 = fightOut 400 g0
      won = case g1.mode of Exploring => True; _ => False
      lost = case g1.mode of Defeated => True; _ => False
      down = length (filter (not . alive) g1.party)
      hpBefore = sum (map (cast . (.hp)) fresh)
      hpAfter = sum (map (\c => cast (max 0 c.hp)) g1.party)
      xpNow = sum (map (.xp) g1.party) `minus` sum (map (.xp) fresh)
  in ({ battles $= S, wins $= (+ (if won then 1 else 0)), losses $= (+ (if lost then 1 else 0))
      , fallen $= (+ down), hpLost $= (+ (hpBefore - hpAfter)), hpMax $= (+ hpBefore)
      , xp $= (+ xpNow), gold $= (+ g1.gold) } s
     , { rng := g1.rng } g)

||| Battles in a row without a rest, until a member falls (at most 30).
streak : List MonsterKind -> List Character -> Game -> (Nat, Game)
streak table party g = go 30 0 ({ party := map refresh party } g)
  where
    go : Nat -> Nat -> Game -> (Nat, Game)
    go Z n g = (n, g)
    go (S k) n g =
      let (kinds, r1) = encounter table g.rng
          (b, r2) = startBattle kinds r1
          g1 = fightOut 400 ({ mode := Fighting b, rng := r2 } g)
      in case g1.mode of
           Exploring => if all alive g1.party then go k (S n) g1 else (n, g1)
           _ => (n, g1)

pct : Nat -> Nat -> String
pct a b = if b == 0 then "-" else show ((100 * cast {to = Integer} a) `div` cast b)

fixed1 : Integer -> Integer -> String
fixed1 a b = if b == 0 then "-" else let t = (10 * a) `div` b in show (t `div` 10) ++ "." ++ show (t `mod` 10)

per : Nat -> Nat -> String
per a b = show (cast {to = Integer} a `div` cast (max 1 b))

pad : Nat -> String -> String
pad n s = s ++ replicate (n `minus` length s) ' '

||| The places to measure: a name and the monster table.
sites : Dungeon -> List (String, List MonsterKind)
sites d = concat (zipWith place [0 .. length d.places] d.places)
  where
    zonesOn : Nat -> List (String, List MonsterKind)
    zonesOn f = map (\(_, (w, n, _, _), ks) => ("world@" ++ show w ++ "," ++ show n, ks))
                    (filter (\(f', _, _) => f' == f) d.zones)

    place : Nat -> Place -> List (String, List MonsterKind)
    place f Overworld = ("world", monstersOn d f) :: zonesOn f
    place f (Town _) = []
    place f (Depth s n) = (show s ++ " B" ++ show (S n), monstersOn d f) :: zonesOn f

||| The guardians, each with the level a party is likely to have when it
||| reaches that dungeon's deepest floor.
guardianFights : List (String, MonsterKind, Nat)
guardianFights = map (\(s, _, _, k) => (show k, k, arrival s)) guardianPosts
  where
    arrival : Site -> Nat
    arrival Sewer = 2
    arrival Wreck = 3
    arrival Shrine = 3
    arrival Tomb = 4
    arrival IceCave = 5
    arrival Mine = 5
    arrival Spring = 6
    arrival FrostKeep = 7
    arrival Castle = 7
    arrival _ = 8

||| The party made all men, all women, or left as it is (mixed).
withSex : Maybe Sex -> List Character -> List Character
withSex Nothing ps = ps
withSex (Just x) ps = map ({ sex := x }) ps

winRate : Nat -> List MonsterKind -> List Character -> Game -> String
winRate n table party g0 =
  let (s, _) = foldl (\acc, _ => once table party acc) (zero, g0) [1 .. n]
  in pct s.wins s.battles ++ "%"

main : IO ()
main = do
  args <- getArgs
  let n = the Nat (fromMaybe 300 (case args of [_, x] => map cast (parsePositive {a = Integer} x); _ => Nothing))
  case dungeon of
    Left e => putStrLn e
    Right d => do
      let g0 = { encounterRate := 0 } (newGame d ["A", "B", "C", "D", "E", "F"] 1)
      putStrLn ("kit costs: linden " ++ show (kitCost Linden1) ++ " G, shops " ++ show (kitCost Shops) ++ " G")
      putStrLn (pad 22 "place" ++ pad 8 "kit" ++ "lv  win% lost% fallen hpLost%  xp/battle gold/battle  monsters")
      putStrLn "battles in a row before a member falls (no rest, at most 30), linden kit:"
      for_ (sites d ++ [("Dragon", [Dragon])]) $ \(name, table) => do
        let cells = map (\lv =>
              let (party, r) = partyAt lv Linden1 (fromSeed (cast (lv * 31 + length name)))
                  (t, _) = foldl (\(acc, g), _ => let (k, g') = streak table party g in (acc + k, g')) (Z, { rng := r } g0) [1 .. 100]
              in "L" ++ show lv ++ " " ++ fixed1 (cast t) 100) [1, 2, 3, 4, 5, 6, 8, 10, 12]
        putStrLn (pad 22 name ++ joinBy "  " cells)
      putStrLn ""
      putStrLn "guardians: win % with the Linden kit at the level of arrival (L) and around it"
      for_ guardianFights $ \(name, k, lv) => do
        let cells = map (\l =>
              let (party, r) = partyAt l Linden1 (fromSeed (cast (l * 131 + length name)))
              in "L" ++ show l ++ " " ++ winRate n [k] party ({ rng := r } g0))
              [lv `minus` 1, lv, lv + 1, lv + 2]
        putStrLn (pad 22 name ++ "arrive L" ++ show lv ++ "   " ++ joinBy "  " cells)
      putStrLn ""
      putStrLn "the Spring by the party's make-up (Linden kit): mixed / all men / all women"
      for_ [("Succubus", [Succubus]), ("Incubus", [Incubus]), ("Spring B1", fromMaybe [] (lookup "Spring B1" (sites d))), ("Spring B2", fromMaybe [] (lookup "Spring B2" (sites d))), ("SpringKeeper", [SpringKeeper])] $ \(name, table) =>
        for_ [4, 6, 8] $ \lv => do
          let (party, r) = partyAt lv Linden1 (fromSeed (cast (lv * 17 + length name)))
              cells = map (\x => winRate n table (withSex x party) ({ rng := r } g0)) [Nothing, Just Male, Just Female]
          putStrLn (pad 22 name ++ "L" ++ pad 4 (show lv) ++ joinBy " / " cells)
      putStrLn ""
      for_ (sites d ++ [("Dragon", [Dragon])]) $ \(name, table) =>
        for_ [Bare, Linden1, Shops] $ \k =>
          for_ [1, 2, 3, 4, 5, 6, 8, 10, 12] $ \lv => do
            let (party, r) = partyAt lv k (fromSeed (cast (lv * 7919 + length name)))
                (s, _) = foldl (\acc, _ => once table party acc) (zero, { rng := r } g0) [1 .. n]
            putStrLn (pad 22 name ++ pad 8 (show k) ++ pad 4 (show lv)
                      ++ pad 5 (pct s.wins s.battles) ++ pad 6 (pct s.losses s.battles)
                      ++ pad 7 (fixed1 (cast s.fallen) (cast s.battles))
                      ++ pad 9 (fixed1 (100 * s.hpLost) s.hpMax)
                      ++ pad 11 (per s.xp s.battles) ++ pad 12 (per s.gold s.battles)
                      ++ show table)

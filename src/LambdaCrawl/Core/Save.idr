||| Saves as text: one item per line, the first line naming the version.
||| See doc/design.md for what is kept.  A battle in progress is never
||| saved; the app saves only outside battle.
module LambdaCrawl.Core.Save

import Data.List
import Data.List1
import Data.String
import LambdaCrawl.Core.Casino
import LambdaCrawl.Core.Class
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Party
import LambdaCrawl.Core.Rng
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Spell

%default total

export
header : String
header = "lambda-crawl save 16"

dirCode : Dir -> String
dirCode North = "N"
dirCode East = "E"
dirCode South = "S"
dirCode West = "W"

parseDir : String -> Maybe Dir
parseDir s = find (\d => dirCode d == s) [North, East, South, West]

classCode : Class -> String
classCode Fighter = "fighter"
classCode Thief = "thief"
classCode Priest = "priest"
classCode Mage = "mage"
classCode Samurai = "samurai"
classCode Lord = "lord"
classCode Ninja = "ninja"
classCode Bishop = "bishop"

parseClass : String -> Maybe Class
parseClass s = find (\c => classCode c == s) allClasses

parseGear : String -> Maybe GearKind
parseGear s = find (\k => show k == s) allGear

raceCode : Race -> String
raceCode r = toLower (show r)

parseRace : String -> Maybe Race
parseRace s = find (\r => raceCode r == s) allRaces

itemCode : Item -> String
itemCode Potion = "potion"
itemCode Antidote = "antidote"
itemCode Herb = "herb"
itemCode IronKey = "key"
itemCode Orb = "orb"
itemCode DragonFang = "fang"
itemCode (Gear k) = "gear:" ++ show k
itemCode (Unknown k) = "unknown:" ++ show k
itemCode ManaPotion = "mana"
itemCode Restorative = "salts"
itemCode Elixir = "elixir"
itemCode GoldNeedle = "needle"
itemCode MapScroll = "map"
itemCode YouthPotion = "youth"
itemCode BrassCog = "cog"
itemCode FireFlask = "flask"
itemCode SmokeBall = "smoke"
itemCode ReturnScroll = "scroll"

parseItem : String -> Maybe Item
parseItem "potion" = Just Potion
parseItem "antidote" = Just Antidote
parseItem "herb" = Just Herb
parseItem "key" = Just IronKey
parseItem "orb" = Just Orb
parseItem "fang" = Just DragonFang
parseItem "mana" = Just ManaPotion
parseItem "salts" = Just Restorative
parseItem "elixir" = Just Elixir
parseItem "needle" = Just GoldNeedle
parseItem "map" = Just MapScroll
parseItem "youth" = Just YouthPotion
parseItem "cog" = Just BrassCog
parseItem "flask" = Just FireFlask
parseItem "smoke" = Just SmokeBall
parseItem "scroll" = Just ReturnScroll
parseItem s = if isPrefixOf "gear:" s then map Gear (parseGear (pack (drop 5 (unpack s))))
              else if isPrefixOf "unknown:" s then map Unknown (parseGear (pack (drop 8 (unpack s)))) else Nothing

modeCode : Mode -> String
modeCode Defeated = "defeated"
modeCode Triumph = "triumph"
modeCode Raided = "raided"
modeCode _ = "exploring"

parseMode : String -> Maybe Mode
parseMode "exploring" = Just Exploring
parseMode "defeated" = Just Defeated
parseMode "triumph" = Just Triumph
parseMode "raided" = Just Raided
parseMode _ = Nothing

parseNat : String -> Maybe Nat
parseNat s = parsePositive {a = Integer} s >>= \n => if n >= 0 then Just (cast n) else Nothing

parseInt : String -> Maybe Int
parseInt s = map cast (parseInteger {a = Integer} s)

parseBits64 : String -> Maybe Bits64
parseBits64 s =
  parsePositive {a = Integer} s >>= \n =>
    if n >= 0 && n < 18446744073709551616 then Just (cast n) else Nothing

parseQuest : String -> Maybe Quest
parseQuest s = find (\q => show q == s) allQuests

parseTaken : String -> Maybe (Quest, Nat)
parseTaken s =
  case forget (split (== ':') s) of
    [q, n] => [| MkPair (parseQuest q) (parseNat n) |]
    _ => Nothing

cellCode : (Nat, Pos) -> String
cellCode (f, p) = show f ++ "," ++ show p.x ++ "," ++ show p.y

parseCell : String -> Maybe (Nat, Pos)
parseCell s =
  case forget (split (== ',') s) of
    [f, x, y] => [| MkPair (parseNat f) [| MkPos (parseInt x) (parseInt y) |] |]
    _ => Nothing

parseBurg : String -> Maybe Burg
parseBurg s = find (\b => show b == s) allBurgs

||| A quest done, with its day; before version 8 there is no day, so day 1.
parseDone : String -> Maybe (Quest, Nat)
parseDone s =
  case forget (split (== ':') s) of
    [q] => map (\x => (x, 1)) (parseQuest q)
    _ => parseTaken s

parseSeen : String -> Maybe (MonsterKind, Nat, Nat)
parseSeen s =
  case forget (split (== ':') s) of
    [k, m, n] => [| (\a, b, c => (a, b, c)) (find (\x => show x == k) allMonsters) (parseNat m) (parseNat n) |]
    _ => Nothing

parseTally : String -> Maybe Tally
parseTally s =
  case the (Maybe (List Nat)) (traverse parseNat (words s)) of
    Just [a, b, c, d, e, f, g] => Just (MkTally a b c d e f g)
    _ => Nothing

parsePicked : String -> Maybe ((Nat, Pos), Nat)
parsePicked s =
  case forget (split (== ':') s) of
    [c, d] => [| MkPair (parseCell c) (parseNat d) |]
    _ => Nothing

memberCode : Character -> String
memberCode c =
  joinBy "|" [ c.name, classCode c.cls, show c.level, show c.hp, show c.maxHp, show c.sp, show c.xp
             , maybe "-" show c.wielded, maybe "-" show c.worn
             , if c.poisoned then "poisoned" else "-", if c.paralyzed then "paralyzed" else "-"
             , raceCode c.race, joinBy "," (map show (abilityList c.abilities))
             , maybe "-" show c.shield, maybe "-" show c.helm
             , if null c.learned then "-" else joinBy "," (map show c.learned)
             , if c.stoned then "stoned" else "-"
             , if c.sex == Female then "female" else "male", show c.age, if c.expired then "expired" else "-" ]

parseMember : String -> Maybe Character
parseMember s =
  case forget (split (== '|') s) of
    [n, c, l, hp, m, sp, xp, w, a] =>
      [| MkCharacter (Just n) (parseClass c) (parseNat l) (parseInt hp) (parseInt m)
                     (parseNat sp) (parseNat xp) (gear w) (gear a) (Just Nothing) (Just Nothing) (Just False) (Just False)
                     (Just Human) (map standard (parseClass c)) (Just []) (Just False) (Just False) (Just False) (Just Male) (Just (12 * startAge Human)) (Just False) |]
    [n, c, l, hp, m, sp, xp, w, a, p, z] =>
      [| MkCharacter (Just n) (parseClass c) (parseNat l) (parseInt hp) (parseInt m)
                     (parseNat sp) (parseNat xp) (gear w) (gear a) (Just Nothing) (Just Nothing) (flag "poisoned" p) (flag "paralyzed" z)
                     (Just Human) (map standard (parseClass c)) (Just []) (Just False) (Just False) (Just False) (Just Male) (Just (12 * startAge Human)) (Just False) |]
    [n, c, l, hp, m, sp, xp, w, a, p, z, r, ab] =>
      [| MkCharacter (Just n) (parseClass c) (parseNat l) (parseInt hp) (parseInt m)
                     (parseNat sp) (parseNat xp) (gear w) (gear a) (Just Nothing) (Just Nothing) (flag "poisoned" p) (flag "paralyzed" z)
                     (parseRace r) (traverse parseInt (forget (split (== ',') ab)) >>= fitting) (Just []) (Just False) (Just False) (Just False)
                     (Just Male) (map (\x => 12 * startAge x) (parseRace r)) (Just False) |]
    [n, c, l, hp, m, sp, xp, w, a, p, z, r, ab, sh, he] =>
      [| MkCharacter (Just n) (parseClass c) (parseNat l) (parseInt hp) (parseInt m)
                     (parseNat sp) (parseNat xp) (gear w) (gear a) (gear sh) (gear he) (flag "poisoned" p) (flag "paralyzed" z)
                     (parseRace r) (traverse parseInt (forget (split (== ',') ab)) >>= fitting) (Just []) (Just False) (Just False) (Just False)
                     (Just Male) (map (\x => 12 * startAge x) (parseRace r)) (Just False) |]
    [n, c, l, hp, m, sp, xp, w, a, p, z, r, ab, sh, he, ls, st] =>
      [| MkCharacter (Just n) (parseClass c) (parseNat l) (parseInt hp) (parseInt m)
                     (parseNat sp) (parseNat xp) (gear w) (gear a) (gear sh) (gear he) (flag "poisoned" p) (flag "paralyzed" z)
                     (parseRace r) (traverse parseInt (forget (split (== ',') ab)) >>= fitting) (spells ls)
                     (Just False) (Just False) (flag "stoned" st) (Just Male) (map (\x => 12 * startAge x) (parseRace r)) (Just False) |]
    [n, c, l, hp, m, sp, xp, w, a, p, z, r, ab, sh, he, ls, st, sx, ag, ex] =>
      [| MkCharacter (Just n) (parseClass c) (parseNat l) (parseInt hp) (parseInt m)
                     (parseNat sp) (parseNat xp) (gear w) (gear a) (gear sh) (gear he) (flag "poisoned" p) (flag "paralyzed" z)
                     (parseRace r) (traverse parseInt (forget (split (== ',') ab)) >>= fitting) (spells ls)
                     (Just False) (Just False) (flag "stoned" st) (sexOf sx) (parseNat ag) (flag "expired" ex) |]
    _ => Nothing
  where
    sexOf : String -> Maybe Sex
    sexOf "male" = Just Male
    sexOf "female" = Just Female
    sexOf _ = Nothing

    flag : String -> String -> Maybe Bool
    flag word v = if v == word then Just True else if v == "-" then Just False else Nothing

    fitting : List Int -> Maybe Abilities
    fitting vs = if all (\v => v >= 3 && v <= abilityMax) vs then fromList vs else Nothing

    gear : String -> Maybe (Maybe GearKind)
    gear "-" = Just Nothing
    gear g = map Just (parseGear g)

    spells : String -> Maybe (List Spell)
    spells "-" = Just []
    spells v = traverse (\x => find (\s => show s == x) allSpells) (forget (split (== ',') v))

numbered : List a -> List (Nat, a)
numbered = go 0
  where
    go : Nat -> List a -> List (Nat, a)
    go _ [] = []
    go i (x :: xs) = (i, x) :: go (S i) xs

export
saveText : Game -> String
saveText g = unlines $
  [ header
  , "floor " ++ show g.floor
  , "pos " ++ show g.pos.x ++ " " ++ show g.pos.y
  , "facing " ++ dirCode g.facing
  , "steps " ++ show g.steps
  , "day " ++ show g.day
  , "gold " ++ show g.gold
  , "rate " ++ show g.encounterRate
  , "rng " ++ show g.rng.s0 ++ " " ++ show g.rng.s1
  -- a fight with the watch is saved as the raid itself, to be met again
  , "mode " ++ (if g.resisting then "raided" else modeCode g.mode)
  , "visited " ++ unwords (map cellCode g.visited)
  , "known " ++ unwords (map cellCode g.known)
  , "items " ++ unwords (map itemCode g.inventory)
  , "quests " ++ unwords (map (\(q, n) => show q ++ ":" ++ show n) g.quests)
  , "done " ++ unwords (map (\(q, d) => show q ++ ":" ++ show d) g.questsDone)
  , "picked " ++ unwords (map (\(c, d) => cellCode c ++ ":" ++ show d) g.picked)
  , "home " ++ show g.home
  , "sanctuary " ++ show g.sanctuary
  , "banned " ++ show g.banned
  , "pulled " ++ show g.pulledOn
  , "clock " ++ show g.clock
  , "bestiary " ++ unwords (map (\(k, m, s) => show k ++ ":" ++ show m ++ ":" ++ show s) g.bestiary)
  , "tally " ++ unwords (map show [g.tally.battles, g.tally.wins, g.tally.fled, g.tally.slain, g.tally.fallen, g.tally.wipes, g.tally.goldWon])
  ] ++ map (("member " ++) . memberCode) g.party
  ++ map (("reserve " ++) . memberCode) g.roster
  ++ concatMap levelLines (numbered g.floors)
  where
    levelLines : (Nat, Level) -> List String
    levelLines (i, l) = ("map " ++ show i) :: map (\r => "row " ++ pack r) l.grid

||| The lines of a save, sorted by kind.
record Parts where
  constructor MkParts
  fields : List (String, String)
  members : List String
  reserves : List String
  ||| The rows of each map, in order.
  maps : List (List String)

sortLine : Parts -> String -> Parts
sortLine ps ln =
  let (k, r) = break (== ' ') ln
      rest = pack (drop 1 (unpack r))
  in case k of
       "member" => { members $= (++ [rest]) } ps
       "reserve" => { reserves $= (++ [rest]) } ps
       "map" => { maps $= (++ [[]]) } ps
       "row" => { maps $= addRow rest } ps
       _ => { fields $= (++ [(k, rest)]) } ps
  where
    addRow : String -> List (List String) -> List (List String)
    addRow row [] = []
    addRow row [m] = [m ++ [row]]
    addRow row (m :: ms) = m :: addRow row ms

||| Read a save made for this dungeon; Nothing if it is broken or its
||| maps do not fit the dungeon any more.
export
loadText : Dungeon -> String -> Maybe Game
loadText d text = do
  (h :: rest) <- Just (lines text)
    | [] => Nothing
  -- Version 15 keeps no monster book and no tallies;
  -- version 14 keeps no time of day;
  -- version 13 keeps no day of the last pull at Russian roulette;
  -- version 12 keeps no ban from Raul and no raid;
  -- version 9 keeps no shields or helms and no sanctuary;
  -- version 8 keeps no home town;
  -- version 7 keeps no days for quests done and no herbs picked;
  -- version 6 has no quests; version 5 also has no races or abilities; version 4 also counts no days;
  -- version 3 also has nobody waiting at the tavern; version 2 also has
  -- no poison or paralysis.
  if not (elem h [header, "lambda-crawl save 15", "lambda-crawl save 14", "lambda-crawl save 13", "lambda-crawl save 12", "lambda-crawl save 11", "lambda-crawl save 10", "lambda-crawl save 9", "lambda-crawl save 8", "lambda-crawl save 7", "lambda-crawl save 6", "lambda-crawl save 5", "lambda-crawl save 4", "lambda-crawl save 3", "lambda-crawl save 2"]) then Nothing else Just ()
  let ps = foldl sortLine (MkParts [] [] [] []) rest
      field : String -> Maybe String
      field k = lookup k ps.fields
  floor0 <- field "floor" >>= parseNat
  [x, y] <- map words (field "pos")
    | _ => Nothing
  pos0 <- [| MkPos (parseInt x) (parseInt y) |]
  facing0 <- field "facing" >>= parseDir
  steps <- field "steps" >>= parseNat
  gold <- field "gold" >>= parseNat
  rate <- field "rate" >>= parseNat
  [a, b] <- map words (field "rng")
    | _ => Nothing
  rng <- [| MkRng (parseBits64 a) (parseBits64 b) |]
  mode <- field "mode" >>= parseMode
  visited0 <- field "visited" >>= traverse parseCell . words
  known0 <- field "known" >>= traverse parseCell . words
  items <- field "items" >>= traverse parseItem . words
  day <- maybe (Just 1) parseNat (field "day")
  quests <- maybe (Just []) (traverse parseTaken . words) (field "quests")
  done <- maybe (Just []) (traverse parseDone . words) (field "done")
  picked0 <- maybe (Just []) (traverse parsePicked . words) (field "picked")
  home <- maybe (Just Linden) parseBurg (field "home")
  sanctuary <- maybe (Just 0) parseNat (field "sanctuary")
  banned <- maybe (Just 0) parseNat (field "banned")
  pulled <- maybe (Just 0) parseNat (field "pulled")
  clock <- maybe (Just 480) parseNat (field "clock")
  bestiary <- maybe (Just []) (traverse parseSeen . words) (field "bestiary")
  tally <- maybe (Just noTally) parseTally (field "tally")
  if clock >= 1440 then Nothing else Just ()
  party <- traverse parseMember ps.members
  roster <- traverse parseMember ps.reserves
  if null party then Nothing else Just ()
  -- Before version 9 the world was the region at (18, 12) of today's:
  -- cells outside move there, and a party in the town starts at its gate.
  let wide = elem h [header, "lambda-crawl save 15", "lambda-crawl save 14", "lambda-crawl save 13", "lambda-crawl save 12", "lambda-crawl save 11", "lambda-crawl save 10", "lambda-crawl save 9"]
      moved : (Nat, Pos) -> Maybe (Nat, Pos)
      moved (f, p) =
        if wide then Just (f, p) else
        case placeOf d f of
          Overworld => Just (f, MkPos (p.x + 18) (p.y + 12))
          Town _ => Nothing
          _ => Just (f, p)
  let (floor, pos, facing) = the (Nat, Pos, Dir) $ case moved (floor0, pos0) of
                               Just (f, p) => (f, p, facing0)
                               Nothing => let (f, p) = gateOf d Linden in (f, p, North)
  let visited = let v = mapMaybe moved visited0 in if elem (floor, pos) v then v else (floor, pos) :: v
      known = mapMaybe moved known0
      picked = mapMaybe (\(c, n) => map (\c' => (c', n)) (moved c)) picked0
  -- A save made before a map was added lacks it; such a map starts as
  -- it is defined.
  if length ps.maps > length d.floors then Nothing else Just ()
  floors <- traverse fitLevel (zip (ps.maps ++ replicate (length d.floors `minus` length ps.maps) []) d.floors)
  level <- getAt floor floors
  if inside level pos then Just () else Nothing
  pure (MkGame d floors floor pos facing steps visited known [] party gold items rng mode rate roster day 0 quests done picked home sanctuary 0 [] 0 banned False Nothing 0 0 pulled clock bestiary tally)
  where
    ||| The world never changes in play, so it always comes from the
    ||| definition: its walls must match its terrain.
    fitLevel : (List String, Level) -> Maybe Level
    fitLevel (rows, orig) =
      if isOutdoor orig || null rows then Just orig else
      case parseLevel orig.name rows of
        Right l => if l.width == orig.width && l.height == orig.height
                      then Just (restoreStairs orig ({ look := orig.look } l)) else Nothing
        Left _ => Nothing

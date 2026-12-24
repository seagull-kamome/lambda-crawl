||| The state of a run and the commands that change it.
module LambdaCrawl.Core.Game

import LambdaCrawl.Core.Race
import Data.List
import Data.Maybe
import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.Casino
import public LambdaCrawl.Core.Clock
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Party
import public LambdaCrawl.Core.Quest
import LambdaCrawl.Core.Rng
import LambdaCrawl.Core.Spell
import public LambdaCrawl.Core.Tally

%default total

public export
data Command
  = Forward | Backward | StrafeLeft | StrafeRight | TurnLeft | TurnRight
  | Interact     -- use the stairs or open the chest underfoot
  | UsePotion          -- on the most wounded member
  | HerbOn Nat          -- a herb for this member, from the camp
  | UseOn Item Nat      -- a mana potion, smelling salts or an elixir for this member
  | ReadScroll          -- the return scroll
  | ReadMap             -- the map scroll
  | Bathe Nat           -- this member steps into the fountain of the Spring
  | DrinkYouth Nat          -- this member drinks from the spring of youth
  | Answer Nat          -- the answer chosen at a riddle door
  | Spin Nat            -- the slot machine, for this stake
  | Deal Nat            -- a poker hand, for this stake
  | Draw (List Bool)    -- the cards held; the others are changed
  | Wheel Nat Bet       -- the roulette wheel, for this stake on this bet
  | Resist              -- fight the watch
  | Surrender           -- give in to the watch
  | Drink Nat           -- a cup for this member, the first one paying the entry
  | StopDrinking        -- take the drinking prize
  | Trigger Nat Nat     -- Russian roulette: this member, for this stake
  | ArenaEnter          -- pay and fight the first round
  | ArenaNext           -- fight the next round
  | ArenaQuit           -- take the purse
  | Knock               -- at a door shut at this hour
  | Retire Nat String Sex Class  -- at the tavern: this member hands over to an heir
  | PotionOn Nat        -- on this member
  | AntidoteOn Nat      -- on this member
  | Buy Nat             -- the n-th item of `shopStock`, at the shop
  | Sell Nat            -- the n-th item of `sellable`, at the shop
  | Lodge Room          -- a night at the inn
  | Care Nat            -- the temple raises or cures this member
  | Unequip Nat Slot    -- take off what this member has in the slot
  | Recruit Sex String Race Abilities Class  -- the tavern makes a new character, who waits there
  | RollBonus           -- the bonus points of a new character
  | TakeQuest Quest     -- from the tavern's board
  | ReportQuests        -- at the tavern, for the quests done
  | Join Nat            -- the n-th waiting character joins the party
  | Leave Nat           -- this member goes to wait at the tavern
  | Swap Nat Nat        -- these two members change places in the line
  | ChangeClass Nat Class  -- this member takes up another class, at the tavern
  | Bivouac             -- a night in the open, from the camp
  | Equip GearKind Nat  -- give this gear to this member
  | EquipUnknown GearKind Nat  -- give this gear, not yet identified, to this member
  | Appraise Nat        -- the shop identifies the n-th of `unknowns`
  | BishopAppraise Nat  -- a bishop tries to identify the n-th of `unknowns`, from the camp
  | CastOutside Nat Spell (Maybe Nat)  -- caster, spell, ally target
  | Give Order   -- the order of the member whose turn it is to choose
  | Run          -- the whole party tries to flee
  | Undo         -- take back the last order
  | Restart      -- after a wipe or a win

public export
Show Command where
  show Forward = "Forward"
  show Backward = "Backward"
  show StrafeLeft = "StrafeLeft"
  show StrafeRight = "StrafeRight"
  show TurnLeft = "TurnLeft"
  show TurnRight = "TurnRight"
  show Interact = "Interact"
  show UsePotion = "UsePotion"
  show (HerbOn i) = "HerbOn " ++ show i
  show (UseOn it i) = "UseOn " ++ show it ++ " " ++ show i
  show ReadScroll = "ReadScroll"
  show ReadMap = "ReadMap"
  show (Bathe i) = "Bathe " ++ show i
  show (DrinkYouth i) = "DrinkYouth " ++ show i
  show (Answer k) = "Answer " ++ show k
  show (Spin n) = "Spin " ++ show n
  show (Deal n) = "Deal " ++ show n
  show (Draw hs) = "Draw " ++ show hs
  show (Wheel n b) = "Wheel " ++ show n ++ " " ++ show b
  show Resist = "Resist"
  show Surrender = "Surrender"
  show (Drink i) = "Drink " ++ show i
  show StopDrinking = "StopDrinking"
  show (Trigger i n) = "Trigger " ++ show i ++ " " ++ show n
  show ArenaEnter = "ArenaEnter"
  show ArenaNext = "ArenaNext"
  show ArenaQuit = "ArenaQuit"
  show Knock = "Knock"
  show (Retire i n x k) = "Retire " ++ show i ++ " " ++ show n ++ " " ++ show x ++ " " ++ show k
  show (PotionOn i) = "PotionOn " ++ show i
  show (AntidoteOn i) = "AntidoteOn " ++ show i
  show (Buy n) = "Buy " ++ show n
  show (Sell n) = "Sell " ++ show n
  show (Lodge r) = "Lodge " ++ show r
  show (Care i) = "Care " ++ show i
  show (Unequip i s) = "Unequip " ++ show i ++ " " ++ show s
  show (Recruit x n r a c) = "Recruit " ++ show x ++ " " ++ show n ++ " " ++ show r ++ " " ++ show a ++ " " ++ show c
  show RollBonus = "RollBonus"
  show (TakeQuest q) = "TakeQuest " ++ show q
  show ReportQuests = "ReportQuests"
  show (Join i) = "Join " ++ show i
  show (Leave i) = "Leave " ++ show i
  show (Swap i j) = "Swap " ++ show i ++ " " ++ show j
  show (ChangeClass i k) = "ChangeClass " ++ show i ++ " " ++ show k
  show Bivouac = "Bivouac"
  show (Equip k i) = "Equip " ++ show k ++ " " ++ show i
  show (EquipUnknown k i) = "EquipUnknown " ++ show k ++ " " ++ show i
  show (Appraise n) = "Appraise " ++ show n
  show (BishopAppraise n) = "BishopAppraise " ++ show n
  show (CastOutside i s t) = "CastOutside " ++ show i ++ " " ++ show s ++ " " ++ show t
  show (Give o) = "Give (" ++ show o ++ ")"
  show Run = "Run"
  show Undo = "Undo"
  show Restart = "Restart"

||| Commands carry only names and numbers, so their text is their identity.
public export
Eq Command where
  a == b = show a == show b

||| `Raided`: the watch has burst into the casino; the party must resist
||| or give in before anything else.
public export
data Mode = Exploring | Fighting Battle | Defeated | Triumph | Raided

public export
record Game where
  constructor MkGame
  dungeon : Dungeon
  ||| The floors as they are now: opened locks and chests are written into
  ||| their grids.
  floors : List Level
  floor : Nat
  pos : Pos
  facing : Dir
  steps : Nat
  ||| Cells the party has stood on, by floor; the automap shows only these.
  visited : List (Nat, Pos)
  ||| Traps the party has spotted or sprung, by floor.
  known : List (Nat, Pos)
  ||| Newest first, at most `noteLimit`.
  notes : List Note
  party : List Character
  gold : Nat
  inventory : List Item
  rng : Rng
  mode : Mode
  ||| One encounter in this many steps on average; 0 for none.
  encounterRate : Nat
  ||| The characters waiting at the tavern.
  roster : List Character
  ||| The day of the adventure, from 1; a night in the open or at the inn
  ||| begins the next.
  day : Nat
  ||| The bonus points last rolled at the tavern; not saved.
  bonus : Nat
  ||| The quests taken, with how far each has gone.
  quests : List (Quest, Nat)
  ||| The quests reported done, with the day of the report.
  questsDone : List (Quest, Nat)
  ||| The herb patches picked, with the day.
  picked : List ((Nat, Pos), Nat)
  ||| The town of the last night at an inn, where Return and a new start
  ||| bring the party.
  home : Burg
  ||| The steps the sanctuary still keeps monsters away for.
  sanctuary : Nat
  ||| How many notes have been added since the game was made or loaded;
  ||| the app uses it to show a round's notes one at a time.
  told : Nat
  ||| The poker hand on the table: the five dealt and the five to draw from;
  ||| empty between hands.  Not saved.
  hand : List Card
  ||| The stake of that hand.
  stake : Nat
  ||| The party may not pass Raul's gate before this day.
  banned : Nat
  ||| The battle going on is with Raul's watch.
  resisting : Bool
  ||| The drinking contest going on: the drinker and the cups down.  Not saved.
  bout : Maybe (Nat, Nat)
  ||| The arena's round being fought or last won; 0 outside the arena.  Not saved.
  arena : Nat
  ||| What the arena owes for the rounds won.
  purse : Nat
  ||| The day of the last pull at Russian roulette; 0 for never.
  pulledOn : Nat
  ||| The time of day, in minutes from midnight.
  clock : Nat
  ||| The monsters met and slain, kept through a wipe.
  bestiary : Bestiary
  ||| The tallies of the adventure, kept through a wipe.
  tally : Tally

noteLimit : Nat
noteLimit = 100

||| Add notes given oldest first.
addNotes : List Note -> Game -> Game
addNotes ns = { notes $= \old => take noteLimit (reverse ns ++ old), told $= (+ length ns)
               , bestiary $= \b => foldl learn b ns, tally $= \t => foldl tallyNote t ns }

add : Eq a => a -> List a -> List a
add x xs = if elem x xs then xs else x :: xs

export
emptyLevel : Level
emptyLevel = MkLevel "" 0 0 [] rock

export
currentLevel : Game -> Level
currentLevel g = maybe emptyLevel id (memberAt g.floor g.floors)

updateLevel : (Level -> Level) -> Game -> Game
updateLevel f g = { floors $= updateAt g.floor f } g

||| The purse a new party sets out with: enough for a weapon or two, or a
||| few potions, at Linden's shop.
export
startingGold : Nat
startingGold = 200

export
newGame : Dungeon -> (names : List String) -> Bits64 -> Game
newGame d names seed =
  let (f, p, dir) = d.start
  in MkGame d d.floors f p dir 0 [(f, p)] [] [Story 2, Story 1, Story 0] (startingParty names) startingGold [] (fromSeed seed) Exploring 12 [] 1 0 [] [] [] Linden 0 0 [] 0 0 False Nothing 0 0 0 480 [] noTally

||| Anywhere in the town, where no monster roams.
export
atTown : Game -> Bool
atTown g = isJust (townOf g.dungeon g.floor)

||| The town the party is in, or the first town.
export
townHere : Game -> Burg
townHere g = fromMaybe Linden (townOf g.dungeon g.floor)

||| The facility whose door the party stands at.
export
facilityHere : Game -> Maybe Facility
facilityHere g = facilityAt g.dungeon g.floor g.pos

export
inBattle : Game -> Maybe Battle
inBattle g = case g.mode of
  Fighting b => Just b
  _ => Nothing

export
has : Item -> Game -> Bool
has i g = elem i g.inventory

||| Coming into the town with the dragon's fang wins.
homecoming : Game -> Game
homecoming g = if atTown g && has DragonFang g then addNotes [Triumphed] ({ mode := Triumph } g) else g

removeOne : Item -> List Item -> List Item
removeOne _ [] = []
removeOne i (x :: xs) = if x == i then xs else x :: removeOne i xs

||| How far the story has gone: 0 before the orb, 1 with it, 2 with the fang.
storySoFar : Game -> Nat
storySoFar g = if has DragonFang g then 2 else if has Orb g then 1 else 0

||| Whether herbs grow on this cell now: never picked, or grown back.
export
herbsGrown : Game -> Bool
herbsGrown g =
  elem (g.floor, g.pos) g.dungeon.herbs
  && maybe True (\d => g.day >= d + regrowDays) (lookup (g.floor, g.pos) g.picked)

pickHerb : Game -> Game
pickHerb g =
  if not (herbsGrown g) then addNotes [HerbsGone] g else
  let g' = { inventory $= (++ [Herb]), picked $= (((g.floor, g.pos), g.day) ::) . filter ((/= (g.floor, g.pos)) . fst) } g
      n = length (filter (== Herb) g'.inventory)
      told = if isJust (lookup HerbGathering g.quests) && n <= questGoal HerbGathering
               then [QuestProgress HerbGathering n] else []
  in addNotes (PickedHerb :: told) g'

||| On arriving, someone to talk to or words on the wall are pointed out.
notice : Game -> Game
notice g =
  case (personAt g.dungeon g.floor g.pos, writingAt g.dungeon g.floor g.pos) of
    (Just who, _) => addNotes [AtPerson who] g
    (_, Just _) => addNotes [WritingHere] g
    _ => if herbsGrown g then addNotes [HerbsHere] g else g

setProgress : Quest -> Nat -> List (Quest, Nat) -> List (Quest, Nat)
setProgress q n = map (\(q', m) => if q' == q then (q', n) else (q', m))

||| `n` more towards quest `q`, if it is taken, up to its goal.
advance : Quest -> Nat -> Game -> Game
advance q n g =
  case lookup q g.quests of
    Nothing => g
    Just m =>
      let m' = min (questGoal q) (m + n)
      in if m' == m then g else addNotes [QuestProgress q m'] ({ quests $= setProgress q m' } g)

||| How far a taken quest has gone; a cloak counts while it is carried.
export
questProgress : Game -> Quest -> Nat
questProgress g LostCloak = if has (Gear Cloak) g then 1 else 0
questProgress g HerbGathering = min (questGoal HerbGathering) (length (filter (== Herb) g.inventory))
questProgress g q =
  case deliverTo q of
    Just b => if isJust (lookup q g.quests) && atTown g && townHere g == b then 1 else 0
    Nothing => maybe 0 id (lookup q g.quests)

||| The direction a movement command goes in.
moveDir : Command -> Dir -> Maybe Dir
moveDir Forward d = Just d
moveDir Backward d = Just (opposite d)
moveDir StrafeLeft d = Just (turnLeft d)
moveDir StrafeRight d = Just (turnRight d)
moveDir _ _ = Nothing

||| After damage outside battle: note the fallen and end the run on a wipe.
checkWipe : Game -> Game
checkWipe g =
  if null (actingIndices g.party) then addNotes [Wiped] ({ mode := Defeated } g) else g

||| Hurt each living member by a fresh roll of `dice`.
hurtAll : Dice -> Game -> Game
hurtAll dice g = foldl one g (livingIndices g.party)
  where
    one : Game -> Nat -> Game
    one g i =
      let (escaped, r0) = maybe (False, g.rng) (\c => lucky c g.rng) (memberAt i g.party)
          (dmg, r) = roll dice r0
          (party', fell) = hurt i dmg g.party
          name = maybe "" (.name) (memberAt i g.party)
      in if escaped then addNotes [Dodged name] ({ rng := r0 } g) else
         addNotes (TrapHurt name dmg :: (if fell then [Fallen name] else []))
           ({ party := party', rng := r } g)

springTrap : Game -> Game
springTrap g =
  let g' : Game = { known $= add (g.floor, g.pos) } g in
  case livingThief g.party of
    Just t =>
      let (spotted, r) = chance 1 2 g'.rng
          g'' : Game = { rng := r } g'
      in if spotted
            then addNotes [TrapAvoided (maybe "" (.name) (memberAt t g.party))] g''
            else checkWipe (hurtAll (MkDice 1 6 0) (addNotes [TrapSprung] g''))
    Nothing => checkWipe (hurtAll (MkDice 1 6 0) (addNotes [TrapSprung] g'))

||| Under the open sky: the world and the towns.
export
underSky : Game -> Bool
underSky g = case placeOf g.dungeon g.floor of
  Dungeon.Overworld => True
  Town _ => True
  _ => False

||| Night on the world's roads, when monsters are about.
nightOut : Game -> Bool
nightOut g = placeOf g.dungeon g.floor == Overworld && phaseOf g.clock == Night

||| How long a step takes: 20 minutes in the open world, 2 elsewhere.
minutesPerStep : Game -> Nat
minutesPerStep g = if placeOf g.dungeon g.floor == Overworld then 20 else 2

||| Let `n` minutes pass; past midnight the day turns.  Under the sky the
||| turn of dawn, day, dusk and night is told.
export
tick : Nat -> Game -> Game
tick n g =
  let t = g.clock + n
      g' = if t >= minutesPerDay then { clock := t `minus` minutesPerDay, day $= S } g else { clock := t } g
  in if phaseOf g'.clock /= phaseOf g.clock && underSky g then addNotes [PhaseTurned (phaseOf g'.clock)] g' else g'

||| Half, rounded down.
halve : Nat -> Nat
halve (S (S k)) = S (halve k)
halve _ = 0

||| The monsters of the night: ghouls, and where the beasts are strong, werewolves.
export
nightKinds : List MonsterKind -> List MonsterKind
nightKinds base = if any (\k => (stats k).xp >= 50) base then [Ghoul, Werewolf] else [Ghoul]

||| Within two steps of a way into a town (its gate on the world map, or
||| the stairs up from the town's own dungeon): monsters keep away there,
||| so a party that steps out has a moment and can always get back.
export
nearTown : Game -> Bool
nearTown g = any near g.dungeon.links
  where
    near : ((Nat, Pos), (Nat, Pos)) -> Bool
    near ((f, p), (t, _)) = f == g.floor && isJust (townOf g.dungeon t)
                            && abs (p.x - g.pos.x) + abs (p.y - g.pos.y) <= 2

||| After a step: perhaps a group of monsters is waiting.
maybeEncounter : Game -> Game
maybeEncounter g =
  if g.encounterRate == 0 || atTown g || nearTown g then g else
  let rate = if nightOut g then max 1 (halve g.encounterRate) else g.encounterRate
      (meet, g1) = chance 1 (if g.sanctuary > 0 then 2 * rate else rate) g.rng
  in if not meet then { rng := g1 } g else
     let base = monstersAt g.dungeon g.floor g.pos
         table = if nightOut g then base ++ nightKinds base else base
         (k1, g2) = pick table g1
         first = maybe Slime id k1
         (two, g3) = chance 1 3 g2
         (three, g4) = chance 1 3 g3
         -- Each group is of a kind not met yet in this battle.
         (k2, g5) = pick (filter (/= first) table) g4
         (k3, g6) = pick (filter (\k => k /= first && Just k /= k2) table) g5
         extra = if two then maybe [] pure k2 ++ (if three then maybe [] pure k3 else []) else []
         (b, g7) = startBattle (first :: extra) g6
     in addNotes [Encounter (map (\gr => (gr.kind, length gr.hp)) b.groups)] ({ rng := g7, mode := Fighting b } g)

||| `months` pass for every member of the party.
ageParty : Nat -> Game -> Game
ageParty months g =
  let (cs, ns, r) = foldl one ([], [], g.rng) g.party
  in addNotes ns ({ party := cs, rng := r } g)
  where
    one : (List Character, List Note, Rng) -> Character -> (List Character, List Note, Rng)
    one (acc, ns, r) c = let (c', ns', r') = ageBy months c r in (acc ++ [c'], ns ++ ns', r')

||| A night in the open.  Outside the town, monsters come one night in
||| four (unless encounters are off) and there is no rest; otherwise a day
||| passes and every member who can act sleeps (see `camp`).  A night is a
||| month older.
||| The day the party wakes on: the next, or, abed after midnight, this one.
wakeDay : Game -> Nat
wakeDay g = if g.clock >= morning then S g.day else g.day

bivouac : Game -> Game
bivouac g =
  let (attacked, r) = chance 1 4 g.rng
  in if not (atTown g) && g.encounterRate > 0 && attacked
       then maybeEncounter ({ encounterRate := 1, sanctuary := 0, rng := r } (addNotes [Ambushed] g))
              |> { encounterRate := g.encounterRate, sanctuary := g.sanctuary }
       else let aches = map (\c => PoisonAche c.name) (filter (\c => canAct c && c.poisoned) g.party)
            in checkWipe (ageParty 1 (addNotes (Camped (wakeDay g) :: aches) ({ party $= map camp, day := wakeDay g, clock := morning, rng := r } g)))
  where
    (|>) : Game -> (Game -> Game) -> Game
    x |> f = f x

||| The dragon waits in its lair until it falls.
lairBattle : Game -> Game
lairBattle g =
  let (b, r) = startBattle [Dragon] g.rng
  in addNotes [DragonRoars, Encounter (map (\gr => (gr.kind, length gr.hp)) b.groups)]
       ({ rng := r, mode := Fighting b } g)

||| A dungeon's guardian bars the way until it falls.
guardianBattle : MonsterKind -> Game -> Game
guardianBattle k g =
  let (b, r) = startBattle [k] g.rng
  in addNotes [GuardianStands k, Encounter (map (\gr => (gr.kind, length gr.hp)) b.groups)]
       ({ rng := r, mode := Fighting b } g)

||| Both fiends of the Spring have fallen at some time.
fiendsSlain : Game -> Bool
fiendsSlain g = snd (seenOf Succubus g.bestiary) > 0 && snd (seenOf Incubus g.bestiary) > 0

||| On a guardian's cell: a battle while it stands; the Spring's keeper
||| sleeps until both fiends have fallen.  Once slain, a guardian is gone
||| for good (the monster book keeps the count through saves and wipes).
guardianHere : Game -> Maybe Game
guardianHere g =
  case guardianAt g.dungeon g.floor g.pos of
    Nothing => Nothing
    Just k => if snd (seenOf k g.bestiary) > 0 then Nothing
              else if k == SpringKeeper && not (fiendsSlain g) then Just (addNotes [SpringSealed] g)
              else Just (guardianBattle k g)

||| Every portcullis in the list, worked by `f`.
gates : (Pos -> Dir -> Level -> Level) -> List (Pos, Dir) -> Level -> Level
gates f gs lv = foldl (\l, (p, d) => f p d l) lv gs

||| The lever here is pulled down (or pushed back up): every portcullis
||| wired to it changes.
pullLever : Bool -> Game -> Game
pullLever down g =
  let flips = case lookup (g.floor, g.pos) g.dungeon.switches of
                Just (Pulls gs) => gates flipGate gs
                _ => id
  in addNotes [LeverPulled] (updateLevel (flips . setCell g.pos (if down then 'l' else 'j')) g)

||| The plates of a floor, up or pressed, with their numbers.
plates : Bool -> Level -> List (Nat, Pos)
plates down lv = concatMap (\n => map (\p => (n, p)) (findAll (Plate n down) lv)) [1 .. 4]

plateChar : Nat -> Bool -> Char
plateChar n down = chr (cast n + (if down then 52 else 48))

||| Stepping on plate `n`: the lowest still up goes down, and the last of
||| them raises the portcullises wired to the plates of this floor; any
||| other plate still up sends every pressed one back up.  (A pressed plate
||| does nothing; the caller only steps on plates still up.)
stepPlate : Nat -> Game -> Game
stepPlate n g =
  if lowest (plates False (currentLevel g)) /= Just n
    then addNotes [PlatesReset] (updateLevel (\l => foldl (\l', (m, p) => setCell p (plateChar m False) l') l (plates True l)) g)
    else let g1 = updateLevel (setCell g.pos (plateChar n True)) g
         in if null (plates False (currentLevel g1))
              then addNotes [PlatesDone] (updateLevel (gates (setGate True) wired) g1)
              else addNotes [PlatePressed] g1
  where
    lowest : List (Nat, Pos) -> Maybe Nat
    lowest = foldr (\(m, _), acc => Just (maybe m (min m) acc)) Nothing

    wired : List (Pos, Dir)
    wired = concatMap (\((f, _), s) => case s of
                                         Opens gs => if f == g.floor then gs else []
                                         _ => []) g.dungeon.switches

||| A shutter floor: the portcullises wired to it drop, if any was up.
shutIn : Game -> Game
shutIn g =
  case lookup (g.floor, g.pos) g.dungeon.switches of
    Just (Shuts gs) => if any (\(p, d) => gateUp (currentLevel g) p d) gs
                         then addNotes [ShutIn] (updateLevel (gates (setGate False) gs) g)
                         else g
    _ => g

||| The riddle of the door the party faces, if it faces one.
export
facingRiddle : Game -> Maybe Nat
facingRiddle g =
  if edgeAt (currentLevel g) g.pos g.facing /= RiddleDoor then Nothing
  else map fst (lookup (g.floor, g.pos, g.facing) g.dungeon.riddles)

||| Answer `k` at the riddle door ahead: the right one opens it for good, a
||| wrong one wakes its guard, and the door may be tried again.
||| Inside Raul's jail.
inJail : Game -> Bool
inJail g = case placeOf g.dungeon g.floor of
             Depth Jail _ => True
             _ => False

answer : Nat -> Game -> Game
answer k g =
  case facingRiddle g of
    Nothing => addNotes [NothingHere] g
    Just _ =>
      case lookup (g.floor, g.pos, g.facing) g.dungeon.riddles of
        Just (_, right) =>
          if k == right then addNotes [RiddleSolved] (updateLevel (solveRiddle g.pos g.facing) g)
          else let (b, r) = startBattle [if inJail g then Watchman else Automaton] g.rng
               in addNotes [RiddleWrong, Encounter (map (\gr => (gr.kind, length gr.hp)) b.groups)]
                    ({ rng := r, mode := Fighting b } g)
        Nothing => addNotes [NothingHere] g

||| What happens on arriving at a cell: the win, a door of the town, the
||| dragon's lair, a trap, then perhaps a battle.
arrive : Game -> Game
arrive g =
  if atTown g && has DragonFang g then homecoming g else
  case facilityHere g of
    Just f => addNotes [AtDoor f] g
    Nothing => fromMaybe (onFeature g) (guardianHere g)
  where
    spin : Nat -> Dir -> Dir
    spin Z d = d
    spin (S k) d = spin k (turnRight d)

    ||| To where the warp or chute leads; the cell there is seen if lit.
    carried : Note -> Game -> Game
    carried n g =
      case lookup (g.floor, g.pos) g.dungeon.warps of
        Nothing => g
        Just (f, p) => let g' : Game = addNotes [n] ({ floor := f, pos := p } g)
                       in if featureAt (currentLevel g') p == Dark then g' else { visited $= add (f, p) } g'

    afterwards : Game -> Game
    afterwards g =
      let g0 = notice g
          g' = if featureAt (currentLevel g) g.pos == Trap then springTrap g0 else g0
      in case g'.mode of
           Exploring => maybeEncounter g'
           _ => g'

    onFeature : Game -> Game
    onFeature g =
      case featureAt (currentLevel g) g.pos of
        Lair => lairBattle g
        Spinner => let (n, r) = uniform 4 g.rng
                   in afterwards ({ rng := r, facing := spin n g.facing } g)
        Warp => afterwards (carried Warped g)
        Chute => afterwards (carried FellThrough g)
        Plate n False => afterwards (stepPlate n g)
        Shutter => afterwards (shutIn g)
        TimeRoom => case (checkWipe (ageParty 12 (addNotes [TimeFlows] g))) of
                      g' => case g'.mode of
                                Defeated => g'
                                _ => afterwards g'
        _ => afterwards g

||| Whether every member of the party may pass a door barred to all but
||| these: men, women, the young (under a third of the race's lifespan) or
||| the old (two thirds of it or more).
export
admits : Bar -> List Character -> Bool
admits Men cs = all (\c => c.sex == Male) cs
admits Women cs = all (\c => c.sex == Female) cs
admits Young cs = all (\c => 3 * years c < lifespan c.race) cs
admits Elder cs = all (\c => 3 * years c >= 2 * lifespan c.race) cs

||| Through a locked edge only with the key, which opens it for good.
passEdge : Dir -> Game -> Maybe (Game, List Note)
passEdge d g =
  case edgeAt (currentLevel g) g.pos d of
    Wall => Nothing
    Locked => if has IronKey g
                 then Just (updateLevel (unlock g.pos d) g, [Unlocked])
                 else Nothing
    Sealed => if has Orb g
                 then Just (updateLevel (unseal g.pos d) g, [Unsealed])
                 else Nothing
    Barred b => if admits b g.party then Just (g, [ThroughDoor]) else Nothing
    Gate => Nothing
    CogDoor => if has BrassCog g
                  then Just (updateLevel (fitCog g.pos d) ({ inventory $= removeOne BrassCog } g), [CogFitted])
                  else Nothing
    RiddleDoor => Nothing
    Door => Just (g, [ThroughDoor])
    Open => Just (g, [])

||| The note for an edge the party cannot pass.
shut : Edge -> Note
shut Locked = LockedDoor
shut Sealed = SealedDoor
shut (Barred b) = BarredDoor b
shut Gate = GateShut
shut CogDoor = CogDoorShut
shut RiddleDoor = RiddleDoorShut
shut _ = Bumped

||| A cell walked into goes on the automap, unless it is dark.
markSeen : Bool -> (Nat, Pos) -> List (Nat, Pos) -> List (Nat, Pos)
markSeen dark p vs = if dark then vs else add p vs

move : Dir -> Game -> Game
move d g =
  let target = offset d g.pos
      lv = currentLevel g
  in if not (inside lv target) then addNotes [Bumped] g else
     case passEdge d g of
       Nothing => addNotes [shut (edgeAt lv g.pos d)] g
       Just (g', ns) =>
         let dark = featureAt lv target == Dark
             ns' = ns ++ (if dark && featureAt lv g.pos /= Dark then [InDarkness] else [])
             g2 = arrive (tick (minutesPerStep g) (addNotes ns' ({ pos := target, steps $= S, visited $= markSeen dark (g.floor, target)
                                                           , party $= map poisonTick } g')))
         in if g2.sanctuary == 0 then g2
            else addNotes (if g2.sanctuary == 1 then [SanctuaryFaded] else []) ({ sanctuary $= (`minus` 1) } g2)

||| Share out the experience among the survivors and take the gold.
reward : Battle -> Game -> Game
reward b g =
  let xp = sum (map (\gr => length gr.hp * (stats gr.kind).xp) b.groups)
      gold = sum (map (\gr => length gr.hp * (stats gr.kind).gold) b.groups)
      living = filter (\i => maybe False present (memberAt i g.party)) (livingIndices g.party)
      share = cast {to = Nat} ((cast {to = Integer} xp) `div` cast (max 1 (length living)))
      (party', ups, rng') = foldl (award share) (g.party, [], g.rng) living
  in addNotes (Victory share gold :: ups)
       ({ party := party', gold $= (+ gold), rng := rng', mode := Exploring } g)
  where
    award : Nat -> (List Character, List Note, Rng) -> Nat -> (List Character, List Note, Rng)
    award share (cs, ns, r) i =
      case memberAt i cs of
        Nothing => (cs, ns, r)
        Just c => let (c', ns', r') = gainXp share c r
                  in (updateAt i (const c') cs, ns ++ ns', r')

||| After a won battle in the lair: the lair is empty and the fang taken.
slay : Battle -> Game -> Game
slay b g =
  if any (\gr => gr.kind == Dragon) b.groups && featureAt (currentLevel g) g.pos == Lair
     then addNotes [DragonSlain] ({ inventory $= (++ [DragonFang]) } (updateLevel (clearCell g.pos) g))
     else g

||| After a won battle each hunt counts the monsters of its kind.
hunted : Battle -> Game -> Game
hunted b g = foldl count g allQuests
  where
    count : Game -> Quest -> Game
    count g q =
      case quarry q of
        Just k => case sum (map (\gr => if gr.kind == k then length gr.hp else 0) b.groups) of
                    Z => g
                    n => advance q n g
        Nothing => g

||| After a won battle: when it felled the last of the Spring's two fiends
||| to fall for the first time, the Spring's keeper wakes.
awaken : Battle -> Game -> Game
awaken b g =
  let killed = \k => sum (map (\gr => if gr.kind == k then length gr.hp else 0) b.groups)
      before = \k => snd (seenOf k g.bestiary) `minus` killed k
  in if fiendsSlain g && (before Succubus == 0 || before Incubus == 0)
          && snd (seenOf SpringKeeper g.bestiary) == 0
       then addNotes [SpringAwakens] g else g

||| After a round.  While nobody can take an order but someone still
||| stands (all asleep), the monsters go on alone, for 20 rounds at most;
||| then the sleepers wake.  Sleep and silence end with the battle.
settle : (List Character, Battle, Rng, List Note, Outcome) -> Game -> Game
settle = go 20
  where
    calm : Game -> Game
    calm g = { party $= map ({ asleep := False, silenced := False }) } g

    go : Nat -> (List Character, Battle, Rng, List Note, Outcome) -> Game -> Game
    go fuel (party, b, r, ns, outcome) g =
      let g' = addNotes ns ({ party := party, rng := r } g)
      in case outcome of
           Ongoing => if not (null (orderIndices party)) then { mode := Fighting b } g' else
                      case fuel of
                        Z => { mode := Fighting b } ({ party $= map ({ asleep := False }) } g')
                        S k => let (p, b2, r2, ns2, out, bag) = fightRoundWith g'.inventory party b r
                               in go k (p, b2, r2, ns2, out) ({ inventory := bag } g')
           -- the arena pays its purse and nothing else: no experience, gold or hunt
           Won => if g'.arena > 0 then addNotes [RoundWon] ({ mode := Exploring } (calm g'))
                  else checkWipe (awaken b (hunted b (slay b (reward b (calm g')))))
           Lost => { mode := Defeated } (calm g')
           Fled => { mode := Exploring } (calm g')

fight : Command -> Battle -> Game -> Game
fight (Give (UseItem it t)) b g =
  if not (has it g) then addNotes [NoneLeft it] g else
  if it == SmokeBall && elem Dragon (standingKinds b.groups) then addNotes [NoFleeing] g else
  give (UseItem it t) b g
  where
    give : Order -> Battle -> Game -> Game
    give o b g =
      case giveOrder g.party o b of
        Nothing => g
        Just b' => case chooser g.party b' of
                     Just _ => { mode := Fighting b' } g
                     Nothing => let (p, b2, r, ns, out, bag) = fightRoundWith g.inventory g.party b' g.rng
                                in settle (p, b2, r, ns, out) ({ inventory := bag } g)
fight (Give o) b g =
  case giveOrder g.party o b of
    Nothing => g
    Just b' => case chooser g.party b' of
                 Just _ => { mode := Fighting b' } g
                 Nothing => let (p, b2, r, ns, out, bag) = fightRoundWith g.inventory g.party b' g.rng
                            in settle (p, b2, r, ns, out) ({ inventory := bag } g)
fight Run b g =
  if elem Dragon (standingKinds b.groups) then addNotes [NoFleeing] g
  else settle (fleeRound g.party b g.rng) g
fight Undo b g = { mode := Fighting (undoOrder b) } g
fight _ _ g = g

openChest : Game -> Game
openChest g =
  case chestAt g.dungeon g.floor g.pos of
    Nothing => addNotes [NothingHere] g
    Just spec =>
      let g1 = updateLevel (clearCell g.pos) g
          g2 : Game = if spec.trapped then trap g1 else g1
      in case g2.mode of
           Exploring => takeLoot spec.loot g2
           _ => g2
  where
    trap : Game -> Game
    trap g =
      let (disarmed, r) = case livingThief g.party of
                            Just _ => chance 2 3 g.rng
                            Nothing => (False, g.rng)
          g' : Game = { rng := r } g
      in if disarmed
            then addNotes [Disarmed (maybe "" (.name) (livingThief g.party >>= \t => memberAt t g.party))] g'
            else case take 1 (livingIndices g.party) of
                   [i] => let (escaped, r0) = maybe (False, g'.rng) (\c => lucky c g'.rng) (memberAt i g.party)
                              (dmg, r') = roll (MkDice 2 4 0) r0
                              (party', fell) = hurt i dmg g.party
                              name = maybe "" (.name) (memberAt i g.party)
                              poisoned = updateAt i (\c => if alive c then { poisoned := True } c else c) party'
                          in if escaped then addNotes [Dodged name] ({ rng := r0 } g') else
                             checkWipe (addNotes (NeedleHurt name dmg :: (if fell then [Fallen name] else [Poisoned name]))
                                          ({ party := poisoned, rng := r' } g'))
                   _ => g'

    takeLoot : Loot -> Game -> Game
    takeLoot (Gold n) g = addNotes [FoundGold n] ({ gold $= (+ n) } g)
    takeLoot (Found i) g = addNotes [FoundItem i] ({ inventory $= (++ [i]) } g)

||| Take the stairs or the entrance on this cell, keeping the facing.
||| The towns that let in only a party of men, or of women.
export
townBar : Burg -> Maybe Bar
townBar Garm = Just Men
townBar Selene = Just Women
townBar _ = Nothing

travel : (Nat, Pos) -> Game -> Game
travel (f, p) g =
  case townOf g.dungeon f of
    Just b => if b == Raul && g.day < g.banned then addNotes [BannedGate (g.banned `minus` g.day)] g else
              case townBar b of
                Just bar => if admits bar g.party then go else addNotes [GateBarred b] g
                Nothing => go
    Nothing =>
      -- the way down from either town into the Spring is barred alike
      case (townOf g.dungeon g.floor >>= townBar, placeOf g.dungeon f) of
        (Just bar, Depth Spring _) => if admits bar g.party then go else addNotes [BarredDoor bar] g
        _ => go
  where
    go : Game
    go = let g' = addNotes [Entered (placeOf g.dungeon f)] ({ floor := f, pos := p, visited $= add (f, p) } g)
         in homecoming (if placeOf g.dungeon f == Depth Labyrinth 4 then advance DeepDescent 1 g' else g')

||| At the fountain that changes a member's sex.
export
atFountain : Game -> Bool
atFountain g = featureAt (currentLevel g) g.pos == SexFountain

||| At the spring of youth.
export
atYouthSpring : Game -> Bool
atYouthSpring g = featureAt (currentLevel g) g.pos == YouthSpring

||| Member `i` drinks from the spring of youth: ten years younger, a level
||| lower.  Level 1 has none to give.
drinkYouth : Nat -> Game -> Game
drinkYouth i g =
  if not (atYouthSpring g) then addNotes [NothingHere] g else
  case memberAt i g.party of
    Nothing => g
    Just c => if not (present c) || c.level <= 1 then addNotes [NoLevelToGive c.name] g else
              let c' = younger 120 (drain c)
              in addNotes [Rejuvenated c.name (years c')] ({ party $= updateAt i (const c') } g)

||| Member `i` steps into the fountain and comes out the other sex.
bathe : Nat -> Game -> Game
bathe i g =
  if not (atFountain g) then addNotes [NothingHere] g else
  case memberAt i g.party of
    Nothing => g
    Just c => let x = if c.sex == Male then Female else Male
              in addNotes [Bathed c.name x] ({ party $= updateAt i ({ sex := x }) } g)

interact : Game -> Game
interact g =
  case linkFrom g.dungeon g.floor g.pos of
    Just to => travel to g
    Nothing =>
      case (personAt g.dungeon g.floor g.pos, writingAt g.dungeon g.floor g.pos) of
        (Just who, _) => addNotes [Talk who (storySoFar g)] g
        (_, Just n) => addNotes [Inscription n] g
        _ => if elem (g.floor, g.pos) g.dungeon.herbs then pickHerb g else case featureAt (currentLevel g) g.pos of
                 Chest => openChest g
                 Lever down => pullLever down g
                 _ => addNotes [if atTown g then InTown else NothingHere] g

potionOn : Nat -> Game -> Game
potionOn i g =
  if not (has Potion g) then addNotes [NoPotion] g else
  case memberAt i g.party of
    Nothing => g
    Just c =>
      if not (present c) || c.hp >= c.maxHp then addNotes [NoNeed] g else
      let (amount, r) = roll (MkDice 2 8 0) g.rng
          healed = min amount (c.maxHp - c.hp)
      in addNotes [UsedPotion c.name healed]
           ({ party $= updateAt i ({ hp $= (+ healed) }), rng := r, inventory $= removeOne Potion } g)

usePotion : Game -> Game
usePotion g =
  if not (has Potion g) then addNotes [NoPotion] g else
  maybe (addNotes [NoNeed] g) (\i => potionOn i g) (mostWounded g.party)

||| Whether a facility is open at this minute of the day: the shop and the
||| temple by day, the casino and the den from dusk till dawn, the inn and
||| the tavern always.
export
isOpen : Facility -> Nat -> Bool
isOpen Shop m = phaseOf m /= Night
isOpen Chapel m = phaseOf m /= Night
isOpen Casino m = phaseOf m == Dusk || phaseOf m == Night
isOpen Den m = phaseOf m == Dusk || phaseOf m == Night
isOpen _ _ = True

||| At the door of this facility, while it is open.
export
atDoor : Facility -> Game -> Bool
atDoor f g = facilityHere g == Just f && isOpen f g.clock

||| A stake the casino takes and the party can pay, at the casino.
canStake : Nat -> Game -> Bool
canStake n g = atDoor Casino g && elem n stakes && n <= g.gold

||| Why a stake was not taken.
refuse : Nat -> Game -> Game
refuse n g = if atDoor Casino g then addNotes [TooPoor n] g else addNotes [NotHere Casino] g

||| After a game is played: one time in forty the watch raids the casino.
raidRoll : Game -> Game
raidRoll g =
  let (k, r) = uniform 40 g.rng
  in if k == 0 then addNotes [RaidCome] ({ rng := r, mode := Raided, bout := Nothing } g) else { rng := r } g

||| The slot machine: the stake goes in, the reels pay what they show.
spin : Nat -> Game -> Game
spin n g =
  if not (canStake n g) then refuse n g else
  let (ss, r) = spinReels g.rng
      won = n * slotPay ss
  in raidRoll (addNotes [SlotStop ss won] ({ gold := (g.gold `minus` n) + won, rng := r } g))

||| A poker hand: the stake goes in, five cards are dealt and five more set
||| aside to draw from.  Only one hand is on the table at a time.
deal : Nat -> Game -> Game
deal n g =
  if not (null g.hand) then g else
  if not (canStake n g) then refuse n g else
  let (cs, r) = drawCards 10 g.rng
  in addNotes [Dealt (take 5 cs)] ({ gold := g.gold `minus` n, hand := cs, stake := n, rng := r } g)

||| Change the cards not held, once, and be paid by the 8/5 table.
draw : List Bool -> Game -> Game
draw hs g =
  case g.hand of
    [] => addNotes [NothingHere] g
    cs => let final = drawHand hs cs
              rank = rankHand final
              won = g.stake * pokerPay rank
          in raidRoll (addNotes [PokerShow final rank won] ({ gold := g.gold + won, hand := [], stake := 0 } g))

||| The roulette wheel: the stake goes on the bet, the ball picks a pocket.
wheel : Nat -> Bet -> Game -> Game
wheel n b g =
  if not (canStake n g) then refuse n g else
  let (k, r) = spinWheel g.rng
      won = n * wheelPay b k
  in raidRoll (addNotes [WheelStop k won] ({ gold := (g.gold `minus` n) + won, rng := r } g))

-------------------------------------------------------------------------------
-- Raul's den

||| The chance in a hundred that this cup, counted from 1, fells the drinker.
export
drinkChance : Nat -> Character -> Nat
drinkChance k c =
  let p = 15 * cast {to = Int} k - 2 * (c.abilities.vit - 10)
  in cast (max 5 (min 95 p))

||| The prize for this many cups down.
export
drinkPrize : Nat -> Nat
drinkPrize k = maybe 0 id (getAt k [0, 40, 60, 90, 130, 180, 250, 350, 500])

||| The cups after which the contest ends, and the first that kills on a fall.
lastCup, deadlyCup : Nat
lastCup = 8
deadlyCup = 7

||| After a cup or a pull: a party left with nobody to act is wiped out;
||| otherwise the watch may raid.
afterBet : Game -> Game
afterBet g =
  let g' = checkWipe g
  in case g'.mode of
       Defeated => g'
       _ => raidRoll g'

||| A cup for member `i`: the first pays the entry of 50 G.
drink : Nat -> Game -> Game
drink i g =
  if not (atDoor Den g) then addNotes [NotHere Den] g else
  case (memberAt i g.party, g.bout) of
    (Nothing, _) => g
    (Just c, Just (j, k)) => if j == i then cup c k g else g
    (Just c, Nothing) =>
      if not (canAct c) then addNotes [NothingHere] g
      else if g.gold < 50 then addNotes [TooPoor 50] g
      else cup c 0 ({ gold $= (`minus` 50) } g)
  where
    cup : Character -> Nat -> Game -> Game
    cup c k g =
      let k' = S k
          (roll, r) = uniform 100 g.rng
      in afterBet $
         if roll < drinkChance k' c
           then let dies = k' >= deadlyCup
                    c' : Character
                    c' = if dies then { hp := 0 } c else { hp := 1, paralyzed := True } c
                in addNotes [Collapsed c.name k' dies] ({ party $= updateAt i (const c'), bout := Nothing, rng := r } g)
           else if k' >= lastCup
             then addNotes [Drank c.name k' (drinkPrize k'), DrinkPaid (drinkPrize k')]
                    ({ gold $= (+ drinkPrize k'), bout := Nothing, rng := r } g)
             else addNotes [Drank c.name k' (drinkPrize k')] ({ bout := Just (i, k'), rng := r } g)

||| Stop drinking and take the prize.
stopDrinking : Game -> Game
stopDrinking g =
  case g.bout of
    Just (_, k) => addNotes [DrinkPaid (drinkPrize k)] ({ gold $= (+ drinkPrize k), bout := Nothing } g)
    Nothing => g

||| Russian roulette: member `i` pulls the trigger for a stake; one chamber
||| in six holds the bullet, the others pay four times the stake.  Once a day.
trigger : Nat -> Nat -> Game -> Game
trigger i n g =
  if not (atDoor Den g) then addNotes [NotHere Den] g else
  if not (elem n stakes) then g else
  if g.pulledOn == g.day then addNotes [PulledToday] g else
  if n > g.gold then addNotes [TooPoor n] g else
  case memberAt i g.party of
    Nothing => g
    Just c =>
      if not (present c) then addNotes [NothingHere] g else
      let (k, r) = uniform 6 g.rng
      in afterBet $
         if k == 0 then addNotes [Shot c.name] ({ party $= updateAt i ({ hp := 0 }), gold $= (`minus` n), rng := r, pulledOn := g.day } g)
         else addNotes [Click c.name (4 * n)] ({ gold := (g.gold `minus` n) + 4 * n, rng := r, pulledOn := g.day } g)

||| The arena's five rounds.
export
arenaFoes : Nat -> List MonsterKind
arenaFoes 1 = [Kobold]
arenaFoes 2 = [Ogre, Skeleton]
arenaFoes 3 = [Troll, Lizardman]
arenaFoes 4 = [Golem, Yeti]
arenaFoes _ = [DeathKnight, DarkMage]

||| What the arena owes after this many rounds won.
export
arenaPurse : Nat -> Nat
arenaPurse k = maybe 0 id (getAt k [0, 150, 400, 800, 1500, 3000])

arenaRounds, arenaFee : Nat
arenaRounds = 5
arenaFee = 200

||| Fight round `k` of the arena.
arenaBout : Nat -> Game -> Game
arenaBout k g =
  let (b, r) = startBattle (arenaFoes k) g.rng
  in addNotes [ArenaBout k, Encounter (map (\gr => (gr.kind, length gr.hp)) b.groups)]
       ({ rng := r, mode := Fighting b, arena := k } g)

arenaEnter : Game -> Game
arenaEnter g =
  if not (atDoor Den g) then addNotes [NotHere Den] g else
  if g.arena > 0 then g else
  if not (all canAct g.party) then addNotes [NotAllFit] g else
  if g.gold < arenaFee then addNotes [TooPoor arenaFee] g else
  arenaBout 1 ({ gold $= (`minus` arenaFee), purse := 0 } g)

arenaNext : Game -> Game
arenaNext g =
  if not (atDoor Den g) || g.arena == 0 || g.arena >= arenaRounds then g else arenaBout (S g.arena) g

arenaQuit : Game -> Game
arenaQuit g =
  if g.arena == 0 then g else
  addNotes [ArenaPaid g.purse] ({ gold $= (+ g.purse), arena := 0, purse := 0 } g)

buy : Nat -> Game -> Game
buy n g =
  if not (atDoor Shop g) then addNotes [NotHere Shop] g else
  case memberAt n (shopStock (townHere g)) of
    Nothing => g
    Just item =>
      let price = itemPrice item
      in if g.gold < price
            then addNotes [TooPoor price] g
            else addNotes [Bought item] ({ gold $= (`minus` price), inventory $= (++ [item]) } g)

||| What the shop buys from the inventory, one entry per kind of item, in
||| the order first acquired.
export
sellable : List Item -> List Item
sellable inv = nub (filter (\i => sellPrice i > 0) inv)

sell : Nat -> Game -> Game
sell n g =
  if not (atDoor Shop g) then addNotes [NotHere Shop] g else
  case getAt n (sellable g.inventory) of
    Nothing => g
    Just item => let price = sellPrice item
                 in addNotes [Sold item price] ({ gold $= (+ price), inventory $= removeOne item } g)

||| A night in this room costs its price for each living member.
export
innCost : Room -> Game -> Nat
innCost r g = roomPrice r * length (livingIndices g.party)

||| Every room gives back all SP; the better rooms give back more HP, and
||| only the suite cures poison.
lodge : Room -> Game -> Game
lodge r g =
  if not (atDoor Inn g) then addNotes [NotHere Inn] g else
  let cost = innCost r g
  in if g.gold < cost then addNotes [TooPoor cost] g
     else addNotes [Lodged r cost]
            ({ gold $= (`minus` cost), party $= map (restFor (roomQuarters r) (r == Suite)), day := wakeDay g, clock := morning
             , home := townHere g } g)
            |> ageParty 1 |> checkWipe
  where
    (|>) : Game -> (Game -> Game) -> Game
    x |> f = f x

||| The temple raises the dead for 50 G a level, back to 1 HP.
export
reviveCost : Character -> Nat
reviveCost c = 50 * c.level

||| The temple cures poison and paralysis for this much.
export
treatCost : Nat
treatCost = 20

raise : Character -> Character
raise c = cure ({ hp := 1, stoned := False } c)

||| The temple turns stone back to flesh for this much.
export
unstoneCost : Nat
unstoneCost = 300

||| The temple breaks a member's cursed gear for this much.
export
uncurseCost : Nat
uncurseCost = 200

||| Whether a member wears a cursed piece.
export
bewitched : Character -> Bool
bewitched c = any (maybe False cursed . flip gearIn c) allSlots

||| The pieces not yet identified, one entry per kind, in the order found.
export
unknowns : List Item -> List Item
unknowns inv = nub (filter (\i => case i of
                                    Unknown _ => True
                                    _ => False) inv)

||| Identify one piece: it becomes the gear it is.
identify : GearKind -> Game -> Game
identify k g = addNotes [Appraised k] ({ inventory $= replaceOne (Unknown k) (Gear k) } g)
  where
    replaceOne : Item -> Item -> List Item -> List Item
    replaceOne _ _ [] = []
    replaceOne a b (x :: xs) = if x == a then b :: xs else x :: replaceOne a b xs

appraise : Nat -> Game -> Game
appraise n g =
  if not (atDoor Shop g) then addNotes [NotHere Shop] g else
  case getAt n (unknowns g.inventory) of
    Just (Unknown k) =>
      let fee = appraiseFee k
      in if g.gold < fee then addNotes [TooPoor fee] g
         else identify k ({ gold $= (`minus` fee) } g)
    _ => g

||| The bishop of the highest level who can act tries: (50 + 5 x level) %,
||| at most 95 %.  A failure leaves the piece as it was.
bishopAppraise : Nat -> Game -> Game
bishopAppraise n g =
  case getAt n (unknowns g.inventory) of
    Just (Unknown k) =>
      case sortBy (\a, b => compare b.level a.level) (filter (\c => canAct c && c.cls == Bishop) g.party) of
        [] => addNotes [NoBishop] g
        (b :: _) =>
          let (ok, r) = chance (min 95 (50 + 5 * b.level)) 100 g.rng
              g' : Game = { rng := r } g
          in if ok then identify k g' else addNotes [AppraiseFailed b.name] g'
    _ => g

||| The temple's care for member `i`: raising the dead, or curing.
care : Nat -> Game -> Game
care i g =
  if not (atDoor Chapel g) then addNotes [NotHere Chapel] g else
  case memberAt i g.party of
    Nothing => g
    Just c =>
      if c.expired then addNotes [GoneForGood c.name] g
      else if not (alive c)
        then let cost = reviveCost c
             in if g.gold < cost then addNotes [CannotAfford c.name cost] g
                else addNotes [Revived c.name] ({ gold $= (`minus` cost), party $= updateAt i raise } g)
      else if c.stoned
        then if g.gold < unstoneCost then addNotes [TooPoor unstoneCost] g
             else addNotes [Unpetrified c.name] ({ gold $= (`minus` unstoneCost), party $= updateAt i ({ stoned := False }) } g)
      else if c.poisoned || c.paralyzed
        then if g.gold < treatCost then addNotes [TooPoor treatCost] g
             else addNotes [Treated c.name] ({ gold $= (`minus` treatCost), party $= updateAt i cure } g)
      else if bewitched c
        then if g.gold < uncurseCost then addNotes [TooPoor uncurseCost] g
             else addNotes [Uncursed c.name] ({ gold $= (`minus` uncurseCost), party $= updateAt i breakCurses } g)
      else addNotes [NoTreatment c.name] g
  where
    breakCurses : Character -> Character
    breakCurses m = foldl (\ch, s => if maybe False cursed (gearIn s ch) then setGear s Nothing ch else ch) m allSlots

||| Take off what a member has in a slot, even from the dead, and put it
||| in the inventory.
unequip : Nat -> Slot -> Game -> Game
unequip i s g =
  case memberAt i g.party of
    Nothing => g
    Just c =>
      case gearIn s c of
        Nothing => g
        Just k => if cursed k then addNotes [StuckCursed c.name k] g
                  else addNotes [TookOff c.name k]
                         ({ party $= updateAt i (setGear s Nothing), inventory $= (++ [Gear k]) } g)

||| An antidote cures one living member of poison.
||| A herb heals 1d4+2.
herbOn : Nat -> Game -> Game
herbOn i g =
  if not (has Herb g) then g else
  case memberAt i g.party of
    Nothing => g
    Just c =>
      if not (present c) || c.hp >= c.maxHp then addNotes [NoNeed] g else
      let (amount, r) = roll (MkDice 1 4 2) g.rng
          healed = min amount (c.maxHp - c.hp)
      in addNotes [UsedHerb c.name healed]
           ({ party $= updateAt i ({ hp $= (+ healed) }), rng := r, inventory $= removeOne Herb } g)

antidoteOn : Nat -> Game -> Game
antidoteOn i g =
  if not (has Antidote g) then g else
  case memberAt i g.party of
    Nothing => g
    Just c =>
      if not (present c) || not c.poisoned then addNotes [NotPoisoned c.name] g
      else addNotes [UsedAntidote c.name] ({ party $= updateAt i cure', inventory $= removeOne Antidote } g)
  where
    cure' : Character -> Character
    cure' m = { poisoned := False } m

||| The tavern holds at most this many characters, in the party and
||| waiting together; a party has at most `partyLimit`.
export
tavernLimit, partyLimit : Nat
tavernLimit = 12
partyLimit = 6

||| 6 to 10 bonus points, and one time in ten 10 more.
rollBonus : Game -> Game
rollBonus g =
  let (n, r1) = uniform 5 g.rng
      (big, r2) = chance 1 10 r1
  in { bonus := 6 + n + (if big then 10 else 0), rng := r2 } g

||| Whether the board offers a quest: not taken, and not done, or done
||| long enough ago if it comes back.
export
offered : Game -> Quest -> Bool
offered g q =
  isNothing (lookup q g.quests)
  && maybe True (\d => repeatable q && g.day >= d + questCooldown) (lookup q g.questsDone)

||| The days until a repeatable quest is offered again, or 0.
export
daysUntilOffered : Game -> Quest -> Nat
daysUntilOffered g q =
  maybe 0 (\d => if repeatable q then (d + questCooldown) `minus` g.day else 0) (lookup q g.questsDone)

||| The quests on the board of this town's tavern.
export
boardOf : Game -> List Quest
boardOf g = filter ((== townHere g) . questFrom) allQuests

takeQuest : Quest -> Game -> Game
takeQuest q g =
  if not (atDoor Tavern g) then addNotes [NotHere Tavern] g else
  if not (offered g q) || questFrom q /= townHere g then addNotes [QuestNotOffered q] g else
  if length g.quests >= questLimit then addNotes [QuestsFull] g else
  addNotes [QuestTaken q] ({ quests $= (++ [(q, 0)]) } g)

dropQuest : Quest -> List (Quest, Nat) -> List (Quest, Nat)
dropQuest q = filter (\(q', _) => q' /= q)

||| Report every quest that is done: its gold, and its experience to each
||| living member.  A found cloak is handed over.
reportQuests : Game -> Game
reportQuests g =
  if not (atDoor Tavern g) then addNotes [NotHere Tavern] g else
  case filter (\q => questProgress g q >= questGoal q) (map fst g.quests) of
    [] => addNotes [NoQuestDone] g
    qs => checkWipe (foldl pay g qs)
  where
    award : Nat -> (List Character, List Note, Rng) -> Nat -> (List Character, List Note, Rng)
    award xp (cs, ns, r) i =
      case memberAt i cs of
        Nothing => (cs, ns, r)
        Just c => let (c', ns', r') = gainXp xp c r in (updateAt i (const c') cs, ns ++ ns', r')

    pay : Game -> Quest -> Game
    pay g q =
      let (gold, xp) = questPay q
          (party', ups, r) = foldl (award xp) (g.party, [], g.rng) (livingIndices g.party)
          items = case q of
                    LostCloak => removeOne (Gear Cloak) g.inventory
                    HerbGathering => foldl (\is, _ => removeOne Herb is) g.inventory [1 .. questGoal q]
                    _ => g.inventory
      in addNotes (QuestDone q gold xp :: ups)
           ({ party := party', rng := r, gold $= (+ gold), inventory := items
            , quests $= dropQuest q, questsDone $= (++ [(q, g.day)]) . filter ((/= q) . fst) } g)

recruitAt : Sex -> String -> Race -> Abilities -> Class -> Game -> Game
recruitAt x n r a c g =
  if not (atDoor Tavern g) then addNotes [NotHere Tavern] g else
  if not (goodName n) then addNotes [BadName] g else
  if any (\m => m.name == n) (g.party ++ g.roster) then addNotes [NameTaken n] g else
  if length g.party + length g.roster >= tavernLimit then addNotes [TavernFull] g else
  if not (withinRace r a && qualifies c a && spent r a <= cast g.bonus) then addNotes [NotQualified c] g else
  addNotes [Recruited n] ({ roster $= (++ [{ sex := x } (recruitAs n r a c)]), bonus := 0 } g)

||| Member `i`, past old age (fallen or not), retires at the tavern and an
||| heir of sex `x` and class `k` named `n` takes the place.  The gear the
||| member wore goes to the inventory; cursed pieces are lost with it.
retire : Nat -> String -> Sex -> Class -> Game -> Game
retire i n x k g =
  if not (atDoor Tavern g) then addNotes [NotHere Tavern] g else
  case memberAt i g.party of
    Nothing => g
    Just c =>
      if not (canRetire c) then addNotes [NotOldEnough c.name] g else
      if not (goodName n) then addNotes [BadName] g else
      if any (\m => m.name == n && m.name /= c.name) (g.party ++ g.roster) then addNotes [NameTaken n] g else
      if not (qualifies k (heirAbilities c)) then addNotes [NotQualified k] g else
      let kept = map Gear (filter (not . cursed) (catMaybes [c.wielded, c.worn, c.shield, c.helm]))
      in addNotes [Retired c.name n] ({ party $= updateAt i (const (heirOf c n x k)), inventory $= (++ kept) } g)

||| Member `i` takes up class `k` at the tavern, if the abilities allow it.
changeClassAt : Nat -> Class -> Game -> Game
changeClassAt i k g =
  if not (atDoor Tavern g) then addNotes [NotHere Tavern] g else
  case memberAt i g.party of
    Nothing => g
    Just c =>
      if not (present c) || c.cls == k || not (qualifies k c.abilities) then addNotes [NotQualified k] g
      else let (c', off) = changeClass k c
           in addNotes [ClassChanged c.name k] ({ party $= updateAt i (const c'), inventory $= (++ map Gear off) } g)

join : Nat -> Game -> Game
join i g =
  if not (atDoor Tavern g) then addNotes [NotHere Tavern] g else
  case getAt i g.roster of
    Nothing => g
    Just c =>
      if length g.party >= partyLimit then addNotes [PartyFull] g
      else addNotes [Joined c.name] ({ party $= (++ [c]), roster $= deleteAt i } g)
  where
    deleteAt : Nat -> List Character -> List Character
    deleteAt _ [] = []
    deleteAt Z (_ :: xs) = xs
    deleteAt (S k) (x :: xs) = x :: deleteAt k xs

||| Member `i` may go to wait if someone able to act stays.
export
canLeave : Nat -> List Character -> Bool
canLeave i cs = not (null (actingIndices (dropAt i cs)))
  where
    dropAt : Nat -> List Character -> List Character
    dropAt _ [] = []
    dropAt Z (_ :: xs) = xs
    dropAt (S k) (x :: xs) = x :: dropAt k xs

leave : Nat -> Game -> Game
leave i g =
  if not (atDoor Tavern g) then addNotes [NotHere Tavern] g else
  case getAt i g.party of
    Nothing => g
    Just c =>
      let rest = dropAt i g.party
      in if not (canLeave i g.party) then addNotes [LastMember] g
         else addNotes [LeftParty c.name] ({ party := rest, roster $= (++ [c]) } g)
  where
    dropAt : Nat -> List Character -> List Character
    dropAt _ [] = []
    dropAt Z (_ :: xs) = xs
    dropAt (S k) (x :: xs) = x :: dropAt k xs

||| Put on `item`, which is the gear `k`, known or not; it is known once
||| worn.  A cursed piece already in the slot stays.
equipAs : Item -> GearKind -> Nat -> Game -> Game
equipAs item k i g =
  case memberAt i g.party of
    Nothing => g
    Just c =>
      if not (has item g) || not (present c) || not (canUse c.cls k)
         then addNotes [CannotEquip c.name k] g
         else let old = gearIn (slotOf k) c in
              case old of
                Just o => if cursed o then addNotes [StuckCursed c.name o] g else put c old
                Nothing => put c old
  where
    put : Character -> Maybe GearKind -> Game
    put c old =
      let c' = setGear (slotOf k) (Just k) c
      in addNotes (Equipped c.name k :: (if cursed k then [CurseStruck c.name k] else []))
           ({ party $= updateAt i (const c')
            , inventory $= \inv => removeOne item inv ++ maybe [] (\o => [Gear o]) old } g)

||| Equip a living member who may use the gear; what they had goes back to
||| the inventory.
equip : GearKind -> Nat -> Game -> Game
equip k = equipAs (Gear k) k

||| Heal member `t` by a roll of `dice` while exploring; no dice heal fully.
healOutside : Maybe Dice -> Game -> Nat -> Game
healOutside dice g t =
  case memberAt t g.party of
    Just c => if not (present c) then g else
              let (amount, r) = maybe (c.maxHp, g.rng) (\d => roll d g.rng) dice
                  healed = min amount (c.maxHp - c.hp)
              in addNotes [Healed c.name healed]
                   ({ party $= updateAt t ({ hp $= (+ healed) }), rng := r } g)
    Nothing => g

||| Whether the party stands in the dark, where nothing is seen.
export
inDarkness : Game -> Bool
inDarkness g = featureAt (currentLevel g) g.pos == Dark

||| Every cell of this map that is not solid rock goes on the automap.
reveal : Game -> Game
reveal g =
  let lv = currentLevel g
      cells = [ MkPos x y | y <- [0 .. cast lv.height - 1], x <- [0 .. cast lv.width - 1]
                         , any (\d => edgeAt lv (MkPos x y) d /= Wall) [North, East, South, West] ]
  in addNotes [MapRevealed] ({ visited $= \vs => foldl (\acc, p => add (g.floor, p) acc) vs cells } g)

readMap : Game -> Game
readMap g =
  if not (has MapScroll g) then addNotes [NoneLeft MapScroll] g
  else reveal (addNotes [UsedItem "" MapScroll] ({ inventory $= removeOne MapScroll } g))

||| Back to the gate of the home town, by the spell or the scroll.
returnHome : Game -> Game
returnHome g =
  let (f, p) = gateOf g.dungeon g.home
  in arrive (addNotes [Returned] ({ floor := f, pos := p, visited $= add (f, p) } g))

||| A mana potion, smelling salts or an elixir for a living member who
||| needs it; the potion, the herb and the antidote have their own commands.
useOn : Item -> Nat -> Game -> Game
useOn it i g =
  if not (has it g) then addNotes [NoneLeft it] g else
  case memberAt i g.party of
    Nothing => g
    Just c =>
      if not (alive c) || not (needs it c) || (c.stoned && it /= GoldNeedle) then addNotes [NoNeed] g else
      let g0 = addNotes [UsedItem c.name it] ({ inventory $= removeOne it } g)
      in case it of
           ManaPotion => let gain = min 3 (maxSp c `minus` c.sp)
                         in addNotes [SpRestored c.name gain] ({ party $= updateAt i ({ sp $= (+ gain) }) } g0)
           Restorative => addNotes [Cured c.name] ({ party $= updateAt i ({ paralyzed := False }) } g0)
           GoldNeedle => addNotes [Unpetrified c.name] ({ party $= updateAt i ({ stoned := False }) } g0)
           YouthPotion => let c' = younger 60 c in addNotes [Rejuvenated c.name (years c')] ({ party $= updateAt i (const c') } g0)
           Elixir => let healed = c.maxHp - c.hp
                         g1 = addNotes [Healed c.name healed] ({ party $= updateAt i ({ hp := c.maxHp }) } g0)
                     in if c.poisoned || c.paralyzed then addNotes [Cured c.name] ({ party $= updateAt i cure } g1) else g1
           _ => g
  where
    needs : Item -> Character -> Bool
    needs ManaPotion c = casts c && c.sp < maxSp c
    needs Restorative c = c.paralyzed
    needs Elixir c = c.hp < c.maxHp || c.poisoned || c.paralyzed
    needs GoldNeedle c = c.stoned
    needs YouthPotion c = years c > startAge c.race
    needs _ _ = False

||| Inside the Clockwork Manor or Raul's jail, where Return does not work.
export
returnSealed : Game -> Bool
returnSealed g = case placeOf g.dungeon g.floor of
                   Depth Manor _ => True
                   Depth Jail _ => True
                   _ => False

readScroll : Game -> Game
readScroll g =
  if not (has ReturnScroll g) then addNotes [NoneLeft ReturnScroll] g
  else if returnSealed g then addNotes [ReturnJammed] g
  else returnHome (addNotes [UsedItem "" ReturnScroll] ({ inventory $= removeOne ReturnScroll } g))

||| Cast a healing or curing spell, or the return, while exploring.
castOutside : Nat -> Spell -> Maybe Nat -> Game -> Game
castOutside i s t g =
  case memberAt i g.party of
    Nothing => g
    Just c =>
      if not (canAct c) || not (outsideBattle s) || not (elem s (spellsOf c))
         || c.sp < spellCost s
         then addNotes [CannotCast c.name s] g
         else if s == Return && returnSealed g then addNotes [ReturnJammed] g
         else let g0 = addNotes [SpellCast c.name s]
                         ({ party $= updateAt i ({ sp $= (`minus` spellCost s) }) } g)
                  dice = join (healDice s c.level)
              in case s of
                   Return => returnHome g0
                   Sanctuary => addNotes [Sanctified] ({ sanctuary := 100 } g0)
                   Clairvoyance => reveal g0
                   Raise => case t >>= \j => map (\m => (j, m)) (memberAt j g0.party) of
                              Just (j, m) => if alive m then addNotes [Fizzled c.name] g0
                                             else if m.expired then addNotes [GoneForGood m.name] g0
                                             else addNotes [Raised m.name] ({ party $= updateAt j revive } g0)
                              Nothing => addNotes [Fizzled c.name] g0
                   StoneCure => case t >>= \j => map (\m => (j, m)) (memberAt j g0.party) of
                                  Just (j, m) => if alive m && m.stoned then addNotes [Unpetrified m.name] ({ party $= updateAt j ({ stoned := False }) } g0)
                                                 else addNotes [Fizzled c.name] g0
                                  Nothing => addNotes [Fizzled c.name] g0
                   Cure => case t >>= \j => map (\m => (j, m)) (memberAt j g0.party) of
                             Just (j, m) => if alive m then addNotes [Cured m.name] ({ party $= updateAt j cure } g0)
                                            else addNotes [Fizzled c.name] g0
                             Nothing => addNotes [Fizzled c.name] g0
                   _ => if aim s == AllAllies then foldl (healOutside dice) g0 (livingIndices g0.party) else
                        case t >>= \j => map (\m => (j, m)) (memberAt j g0.party) of
                          Just (j, m) => if not (alive m) then addNotes [Fizzled c.name] g0 else
                                         let g1 = healOutside dice g0 j
                                         in if s == FullHeal && (m.poisoned || m.paralyzed)
                                              then addNotes [Cured m.name] ({ party $= updateAt j cure } g1) else g1
                          Nothing => addNotes [Fizzled c.name] g0

explore : Command -> Game -> Game
explore TurnLeft g = { facing $= turnLeft } g
explore TurnRight g = { facing $= turnRight } g
explore Interact g = interact g
explore UsePotion g = usePotion g
explore (PotionOn i) g = potionOn i g
explore (HerbOn i) g = herbOn i g
explore (UseOn it i) g = useOn it i g
explore ReadScroll g = readScroll g
explore ReadMap g = readMap g
explore (Bathe i) g = bathe i g
explore (DrinkYouth i) g = drinkYouth i g
explore (Answer k) g = answer k g
explore (Spin n) g = spin n g
explore (Deal n) g = deal n g
explore (Draw hs) g = draw hs g
explore (Wheel n b) g = wheel n b g
explore (Drink i) g = drink i g
explore StopDrinking g = stopDrinking g
explore (Trigger i n) g = trigger i n g
explore ArenaEnter g = arenaEnter g
explore ArenaNext g = arenaNext g
explore ArenaQuit g = arenaQuit g
explore Knock g = maybe g (\f => if isOpen f g.clock then g else addNotes [Closed f] g) (facilityHere g)
explore (Retire i n x k) g = retire i n x k g
explore (Buy n) g = buy n g
explore (AntidoteOn i) g = antidoteOn i g
explore (Sell n) g = sell n g
explore (Lodge r) g = lodge r g
explore (Care i) g = care i g
explore (Unequip i s) g = unequip i s g
explore (Recruit x n r a c) g = recruitAt x n r a c g
explore RollBonus g = rollBonus g
explore (TakeQuest q) g = takeQuest q g
explore ReportQuests g = reportQuests g
explore (Join i) g = join i g
explore (Leave i) g = leave i g
explore (Swap i j) g = { party $= swapAt i j } g
explore (ChangeClass i k) g = changeClassAt i k g
explore Bivouac g = bivouac g
explore (Equip k i) g = equip k i g
explore (EquipUnknown k i) g = equipAs (Unknown k) k i g
explore (Appraise n) g = appraise n g
explore (BishopAppraise n) g = bishopAppraise n g
explore (CastOutside i s t) g = castOutside i s t g
explore c g = maybe g (\d => move d g) (moveDir c g.facing)

||| Start again with a fresh party and fresh floors; only the generator and
||| the encounter rate carry over.
restart : Game -> Game
restart g =
  let (f, p) = gateOf g.dungeon g.home
  in { rng := g.rng, encounterRate := g.encounterRate, party := map again g.party, roster := map again g.roster
     , home := g.home, floor := f, pos := p, visited := [(f, p)], banned := g.banned
     , bestiary := g.bestiary, tally := g.tally }
       (newGame g.dungeon [] 0)

  where
    again : Character -> Character
    again c = { sex := c.sex } (recruitAs c.name c.race c.abilities c.cls)

||| The watch's raid, met with force: a fight with two bands of the watch.
resist : Game -> Game
resist g =
  let (b, r) = startBattle [Watchman, Watchman] g.rng
  in addNotes [Encounter (map (\gr => (gr.kind, length gr.hp)) b.groups)]
       ({ rng := r, mode := Fighting b, resisting := True } g)

||| The cell of Raul's jail, on its lower floor.
export
jailCell : Dungeon -> Maybe (Nat, Pos)
jailCell d = map (\f => (f, MkPos 1 1)) (go 0 d.places)
  where
    go : Nat -> List Place -> Maybe Nat
    go _ [] = Nothing
    go i (x :: xs) = if x == Depth Jail 1 then Just i else go (S i) xs

||| The jail as it was built, its levers, plates and portcullises set back,
||| but its chests as they are: an opened chest stays open.
freshJail : Game -> Game
freshJail g = { floors := go 0 g.floors g.dungeon.floors } g
  where
    keep : Char -> Char -> Char
    keep now built = if built == '$' && now /= '$' then now else built

    go : Nat -> List Level -> List Level -> List Level
    go i (now :: ls) (built :: bs) =
      (case placeOf g.dungeon i of
         Depth Jail _ => { grid := zipWith (zipWith keep) now.grid built.grid } built
         _ => now) :: go (S i) ls bs
    go _ ls _ = ls

||| The watch's raid, given in to: half the gold is taken and the party is
||| locked in the jail's cell, the jail set as it was built.
surrender : Game -> Game
surrender g =
  let taken = half g.gold
  in case jailCell g.dungeon of
       Nothing => g
       Just (f, p) => addNotes [Imprisoned taken]
                        (freshJail ({ gold := g.gold `minus` taken, mode := Exploring, floor := f, pos := p, facing := East
                                    , visited $= add (f, p) } g))
  where
    half : Nat -> Nat
    half (S (S k)) = S (half k)
    half _ = 0

||| After a round with the watch: won or run from, the party is out of Raul
||| and may not come back for seven days; lost, it is a wipe as any other.
afterRaid : Game -> Game
afterRaid g =
  if not g.resisting then g else
  case g.mode of
    Fighting _ => g
    Exploring => case lookup (gateOf g.dungeon Raul) g.dungeon.links of
                   Just (f, p) => addNotes [FledTown]
                                    ({ floor := f, pos := p, visited $= add (f, p), banned := g.day + 7, resisting := False } g)
                   Nothing => { resisting := False } g
    _ => { resisting := False } g

||| After a round in the arena: the fallen are patched up with 1 HP; a round
||| won adds to the purse (the fifth pays it), a round lost or run from
||| loses it, and a lost one is no wipe.
afterArena : Game -> Game -> Game
afterArena old g =
  if g.arena == 0 then g else
  case g.mode of
    Fighting _ => g
    Defeated => addNotes [ArenaLost] ({ mode := Exploring, party $= map patch, arena := 0, purse := 0 } g)
    _ =>
      let won = any isVictory (take (g.told `minus` old.told) g.notes)
          k = g.arena
          g' = { party $= map patch } g
      in if not won then addNotes [ArenaLeft] ({ arena := 0, purse := 0 } g')
         else if k >= arenaRounds
           then addNotes [ArenaChampion (arenaPurse k)] ({ gold $= (+ arenaPurse k), arena := 0, purse := 0 } g')
         else addNotes [ArenaWon k (arenaPurse k)] ({ purse := arenaPurse k } g')
  where
    patch : Character -> Character
    patch c = if canAct c || c.expired then c else revive c

    isVictory : Note -> Bool
    isVictory RoundWon = True
    isVictory _ = False

||| Leaving the den's door gives up a drink half drunk and the arena's purse.
leaveDen : Game -> Game
leaveDen g =
  if atDoor Den g || (isNothing g.bout && g.arena == 0) then g else
  case g.mode of
    Exploring => addNotes (if g.arena > 0 then [ArenaLeft] else []) ({ bout := Nothing, arena := 0, purse := 0 } g)
    _ => g

export
step : Command -> Game -> Game
step c g =
  case g.mode of
    Exploring => leaveDen (explore c g)
    Fighting b => afterArena g (afterRaid (fight c b g))
    Raided => case c of
                Resist => resist g
                Surrender => surrender g
                _ => g
    _ => case c of
           Restart => restart g
           _ => g

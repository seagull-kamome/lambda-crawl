||| The state of a run and the commands that change it.
module LambdaCrawl.Core.Game

import Data.List
import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Party
import LambdaCrawl.Core.Rng

%default total

public export
data Command
  = Forward | Backward | StrafeLeft | StrafeRight | TurnLeft | TurnRight
  | Rest
  | Give Order   -- the order of the member whose turn it is to choose
  | Run          -- the whole party tries to flee
  | Undo         -- take back the last order
  | Restart      -- after a wipe

public export
data Mode = Exploring | Fighting Battle | Defeated

public export
record Game where
  constructor MkGame
  level : Level
  entrance : Pos
  start : Dir
  pos : Pos
  facing : Dir
  steps : Nat
  ||| Cells the party has stood on; the automap shows only these.
  visited : List Pos
  ||| Newest first, at most `noteLimit`.
  notes : List Note
  party : List Character
  gold : Nat
  rng : Rng
  mode : Mode
  ||| One encounter in this many steps on average; 0 for none.
  encounterRate : Nat

noteLimit : Nat
noteLimit = 20

||| Add notes given oldest first.
addNotes : List Note -> Game -> Game
addNotes ns = { notes $= \old => take noteLimit (reverse ns ++ old) }

visit : Pos -> List Pos -> List Pos
visit p ps = if elem p ps then ps else p :: ps

export
newGame : Level -> (Pos, Dir) -> Bits64 -> Game
newGame lv (p, d) seed =
  MkGame lv p d p d 0 [p] [] startingParty 0 (fromSeed seed) Exploring 12

export
inBattle : Game -> Maybe Battle
inBattle g = case g.mode of
  Fighting b => Just b
  _ => Nothing

||| The direction a movement command goes in.
moveDir : Command -> Dir -> Maybe Dir
moveDir Forward d = Just d
moveDir Backward d = Just (opposite d)
moveDir StrafeLeft d = Just (turnLeft d)
moveDir StrafeRight d = Just (turnRight d)
moveDir _ _ = Nothing

||| After a step: perhaps a group of monsters is waiting.
maybeEncounter : Game -> Game
maybeEncounter g =
  if g.encounterRate == 0 || g.pos == g.entrance then g else
  let (meet, g1) = chance 1 g.encounterRate g.rng
  in if not meet then { rng := g1 } g else
     let (k, g2) = pick floor1Monsters g1
         (b, g3) = startBattle (maybe Slime id k) g2
     in addNotes [Encounter b.kind (length b.foes)] ({ rng := g3, mode := Fighting b } g)

move : Dir -> Game -> Game
move d g =
  let target = offset d g.pos
  in case edgeAt g.level g.pos d of
       Wall => addNotes [Bumped] g
       e => if not (inside g.level target)
               then addNotes [Bumped] g
               else maybeEncounter
                      (addNotes (if e == Door then [ThroughDoor] else [])
                        ({ pos := target, steps $= S, visited $= visit target } g))

||| Share out the experience among the survivors and take the gold.
reward : Battle -> Game -> Game
reward b g =
  let st = stats b.kind
      n = length b.foes
      living = livingIndices g.party
      share = cast {to = Nat} ((cast {to = Integer} (n * st.xp)) `div` cast (max 1 (length living)))
      (party', ups, rng') = foldl (award share) (g.party, [], g.rng) living
  in addNotes (Victory share (n * st.gold) :: ups)
       ({ party := party', gold $= (+ n * st.gold), rng := rng', mode := Exploring } g)
  where
    award : Nat -> (List Character, List Note, Rng) -> Nat -> (List Character, List Note, Rng)
    award share (cs, ns, r) i =
      case memberAt i cs of
        Nothing => (cs, ns, r)
        Just c => let (c', ns', r') = gainXp share c r
                  in (updateAt i (const c') cs, ns ++ ns', r')

settle : (List Character, Battle, Rng, List Note, Outcome) -> Game -> Game
settle (party, b, r, ns, outcome) g =
  let g' = addNotes ns ({ party := party, rng := r } g)
  in case outcome of
       Ongoing => { mode := Fighting b } g'
       Won => reward b g'
       Lost => { mode := Defeated } g'
       Fled => { mode := Exploring } g'

fight : Command -> Battle -> Game -> Game
fight (Give o) b g =
  case giveOrder g.party o b of
    Nothing => g
    Just b' => case chooser g.party b' of
                 Just _ => { mode := Fighting b' } g
                 Nothing => settle (fightRound g.party b' g.rng) g
fight Run b g = settle (fleeRound g.party b g.rng) g
fight Undo b g = { mode := Fighting (undoOrder b) } g
fight _ _ g = g

explore : Command -> Game -> Game
explore TurnLeft g = { facing $= turnLeft } g
explore TurnRight g = { facing $= turnRight } g
explore Rest g =
  if g.pos == g.entrance
     then addNotes [Rested] ({ party $= map rest } g)
     else addNotes [NoRestHere] g
explore c g = maybe g (\d => move d g) (moveDir c g.facing)

||| Start again from the entrance with a fresh party; the generator goes on.
restart : Game -> Game
restart g =
  { pos := g.entrance, facing := g.start, steps := 0, visited := [g.entrance]
  , notes := [], party := startingParty, gold := 0, mode := Exploring } g

export
step : Command -> Game -> Game
step c g =
  case g.mode of
    Exploring => explore c g
    Fighting b => fight c b g
    Defeated => case c of
                  Restart => restart g
                  _ => g

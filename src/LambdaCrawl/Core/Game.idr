||| The state of a run and the commands that change it.
module LambdaCrawl.Core.Game

import Data.List
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level

%default total

public export
data Command
  = Forward | Backward | StrafeLeft | StrafeRight | TurnLeft | TurnRight

||| Something that happened, for the message log.  The App turns these into
||| text so the core stays free of any language.
public export
data Note = Bumped | ThroughDoor

public export
Show Note where
  show Bumped = "Bumped"
  show ThroughDoor = "ThroughDoor"

public export
Eq Note where
  Bumped == Bumped = True
  ThroughDoor == ThroughDoor = True
  _ == _ = False

public export
record Game where
  constructor MkGame
  level : Level
  pos : Pos
  facing : Dir
  steps : Nat
  ||| Cells the party has stood on; the automap shows only these.
  visited : List Pos
  ||| Newest first, at most `noteLimit`.
  notes : List Note

noteLimit : Nat
noteLimit = 20

addNote : Note -> List Note -> List Note
addNote n ns = take noteLimit (n :: ns)

visit : Pos -> List Pos -> List Pos
visit p ps = if elem p ps then ps else p :: ps

export
newGame : Level -> (Pos, Dir) -> Game
newGame lv (p, d) = MkGame lv p d 0 [p] []

||| The direction a movement command goes in, or `Nothing` for a turn.
moveDir : Command -> Dir -> Maybe Dir
moveDir Forward d = Just d
moveDir Backward d = Just (opposite d)
moveDir StrafeLeft d = Just (turnLeft d)
moveDir StrafeRight d = Just (turnRight d)
moveDir TurnLeft _ = Nothing
moveDir TurnRight _ = Nothing

move : Dir -> Game -> Game
move d g =
  let target = offset d g.pos
  in case edgeAt g.level g.pos d of
       Wall => { notes $= addNote Bumped } g
       e => if not (inside g.level target)
               then { notes $= addNote Bumped } g
               else { pos := target
                    , steps $= S
                    , visited $= visit target
                    , notes $= (if e == Door then addNote ThroughDoor else id)
                    } g

export
step : Command -> Game -> Game
step TurnLeft g = { facing $= turnLeft } g
step TurnRight g = { facing $= turnRight } g
step c g = maybe g (\d => move d g) (moveDir c g.facing)

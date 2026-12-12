||| The test runner: pure core, view and rasterizer checks.  Golden
||| pictures are read from `tests/golden`, so run it from the project root.
module TestMain

import Data.Either
import Data.List
import Data.String
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level
import LambdaCrawl.Core.Maps
import LambdaCrawl.Core.View
import LambdaCrawl.Render.Automap
import LambdaCrawl.Render.Raster
import System
import System.File

%default covering

record Result where
  constructor MkResult
  name : String
  ok : Bool
  detail : String

check : Show a => Eq a => String -> (expected, actual : a) -> Result
check n e a = MkResult n (e == a) ("expected " ++ show e ++ ", got " ++ show a)

level : Level
level = case parseLevel "floor1" floor1 of
          Right lv => lv
          Left _ => MkLevel "broken" 0 0 []

start : Game
start = newGame level floor1Start

run : List Command -> Game -> Game
run cs g = foldl (flip step) g cs

at : Pos -> Dir -> Game
at p d = newGame level (p, d)

isPlayer : MapCell -> Bool
isPlayer (_, _, _, MapPlayer) = True
isPlayer _ = False

levelTests : List Result
levelTests =
  [ check "floor1 parses" True (isRight (parseLevel "floor1" floor1))
  , check "floor1 width" 10 level.width
  , check "floor1 height" 9 level.height
  , check "ragged rows are rejected" False (isRight (parseLevel "bad" ["+-+", "|.", "+-+"]))
  , check "even size is rejected" False (isRight (parseLevel "bad" ["+-+-", "|. .", "+-+-", "|. ."]))
  , check "outer wall" Wall (edgeAt level (MkPos 0 8) West)
  , check "opening" Open (edgeAt level (MkPos 0 8) North)
  , check "door" Door (edgeAt level (MkPos 2 2) East)
  , check "door from the other side" Door (edgeAt level (MkPos 3 2) West)
  , check "outside is rock" Wall (edgeAt level (MkPos (-1) 0) East)
  ]

moveTests : List Result
moveTests =
  [ check "forward" (MkPos 0 7) (run [Forward] start).pos
  , check "blocked forward keeps position" (MkPos 0 7) (run [Forward, Forward] start).pos
  , check "blocked forward notes a bump" [Bumped] (run [Forward, Forward] start).notes
  , check "turns do not move" (MkPos 0 8) (run [TurnLeft, TurnRight, TurnRight] start).pos
  , check "turn right faces east" East (run [TurnRight] start).facing
  , check "four left turns" North (run [TurnLeft, TurnLeft, TurnLeft, TurnLeft] start).facing
  , check "strafe right" (MkPos 1 8) (run [StrafeRight] start).pos
  , check "strafe keeps facing" North (run [StrafeRight] start).facing
  , check "backward into the outer wall" (MkPos 0 8) (run [Backward] start).pos
  , check "steps count only moves" 2 (run [Forward, Forward, TurnRight, Forward] start).steps
  , check "through a door" (MkPos 3 2) (run [Forward] (at (MkPos 2 2) East)).pos
  , check "door is noted" [ThroughDoor] (run [Forward] (at (MkPos 2 2) East)).notes
  , check "visited cells" [MkPos 1 7, MkPos 0 7, MkPos 0 8]
          (run [Forward, TurnRight, Forward, TurnLeft, TurnLeft, TurnLeft, Forward] start).visited
  ]

viewTests : List Result
viewTests =
  [ check "bands facing north"
      [ MkBand Open Wall Open Wall Wall
      , MkBand Wall Wall Open Wall Wall
      , MkBand Open Wall Open Wall Open
      , MkBand Open Wall Wall Wall Wall ]
      (viewBands viewDepth level (MkPos 0 8) North)
  , check "bands facing east"
      [ MkBand Open Open Wall Open Wall
      , MkBand Open Wall Wall Open Wall
      , MkBand Open Wall Wall Open Wall
      , MkBand Open Wall Wall Open Wall ]
      (viewBands viewDepth level (MkPos 0 8) East)
  , check "view size" (cast viewH, replicate (cast viewH) (cast viewW))
          (length (asciiView []), map length (asciiView []))
  , check "picture is left-right symmetric in a closed corridor"
          True (let p = asciiView (replicate 4 (MkBand Open Wall Wall Wall Wall))
                in map (pack . reverse . unpack) p == p)
  , check "automap marks the player" [(14, 7, '^')]
          (map (\(x, y, c, _) => (x, y, c)) (filter isPlayer (automap start)))
  ]

||| Cells reachable from `p` through edges that are not walls.
reachable : Level -> Pos -> List Pos
reachable lv p = go (lv.width * lv.height) [p] [p]
  where
    next : Pos -> List Pos
    next q = [ offset d q | d <- [North, East, South, West]
                          , edgeAt lv q d /= Wall, inside lv (offset d q) ]

    go : Nat -> (seen, frontier : List Pos) -> List Pos
    go Z seen _ = seen
    go _ seen [] = seen
    go (S k) seen frontier =
      let new = nub (filter (\q => not (elem q seen)) (concatMap next frontier))
      in go k (seen ++ new) new

layoutTests : List Result
layoutTests =
  [ check "every cell of floor1 is reachable" (level.width * level.height)
          (length (reachable level (fst floor1Start))) ]

golden : String -> Pos -> Dir -> IO Result
golden file p d = do
  let path = "tests/golden/" ++ file ++ ".txt"
  r <- readFile path
  pure $ case r of
    Left e => MkResult ("golden " ++ file) False ("cannot read " ++ path ++ ": " ++ show e)
    Right s =>
      let actual = asciiView (viewBands viewDepth level p d)
      in MkResult ("golden " ++ file) (lines s == actual)
                  ("picture differs; actual:\n" ++ unlines actual)

main : IO ()
main = do
  goldens <- sequence
    [ golden "start-north" (MkPos 0 8) North
    , golden "start-east" (MkPos 0 8) East
    , golden "door-east" (MkPos 2 2) East 
    , golden "door-through-left-opening" (MkPos 2 3) East ]
  let results = levelTests ++ layoutTests ++ moveTests ++ viewTests ++ goldens
      failed = filter (not . ok) results
  for_ failed $ \r => putStrLn ("FAIL " ++ r.name ++ ": " ++ r.detail)
  putStrLn (show (length results `minus` length failed) ++ "/" ++ show (length results) ++ " passed")
  if null failed then exitSuccess else exitFailure

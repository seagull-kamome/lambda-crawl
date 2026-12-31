||| The test runner: pure core, view and rasterizer checks.  Golden
||| pictures are read from `tests/golden`, so run it from the project root.
module TestMain

import Data.Either
import Data.List
import Data.List1
import Data.Maybe
import Data.String
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level
import LambdaCrawl.Core.Maps
import LambdaCrawl.Core.View
import LambdaCrawl.Core.Party
import LambdaCrawl.Core.Rng
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Casino
import LambdaCrawl.App.Config
import LambdaCrawl.Render.Flash
import LambdaCrawl.App.Lang
import LambdaCrawl.App.Text
import LambdaCrawl.App.Menu
import LambdaCrawl.App.Label
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Spell
import LambdaCrawl.Core.World
import LambdaCrawl.Render.Theme
import TermUI.Style
import TermUI.Len
import TermUI.Width
import LambdaCrawl.Core.Save
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Race
import LambdaCrawl.Render.Sprite
import LambdaCrawl.Render.Automap
import LambdaCrawl.Render.Raster
import LambdaCrawl.App.Model
import LambdaCrawl.App.Program
import TermUI.Input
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
          Left _ => MkLevel "broken" 0 0 [] rock

dun : Dungeon
dun = case dungeon of
        Right d => d
        Left _ => MkDungeon [] [] (0, MkPos 0 0, North) (0, MkPos 0 0) [] [] [] [] [] [] [] [] [] [] [] []

||| The Japanese names, so the notes in the tests do not depend on a catalogue.
names : List String
names = ["アルド", "ベルカ", "ゴウ", "シオン", "ミラ", "ネロ"]

||| At the entrance of the labyrinth, B1, facing north, with no encounters
||| and an empty purse, so the gold a test sees is what it earned.
||| Every other element, from the first.
everyOther : List a -> List a
everyOther (x :: _ :: xs) = x :: everyOther xs
everyOther xs = xs

||| A key, as the guides write it.
keyName : Key -> String
keyName (KChar c) = singleton c
keyName KEnter = "Enter"
keyName KBackspace = "BS"
keyName KEscape = "Esc"
keyName _ = "?key"

start : Game
start = { notes := [], encounterRate := 0, floor := 0, pos := MkPos 0 8, facing := North, visited := [(0, MkPos 0 8)], gold := 0 }
          (newGame dun names 1)

||| On the town's cell.
town : Game
town = { floor := fst dun.town, pos := snd dun.town, visited := [dun.town] } start

||| At the door of a facility of the town.
atDoorOf : Char -> Game
atDoorOf c =
  let p = maybe (MkPos 0 0) id (head' (cellsOf c townRows))
  in { pos := p, visited := [(townMap, p)] } town

inn, shop, chapel, tavern : Game
inn = atDoorOf 'i'
shop = atDoorOf 's'
chapel = atDoorOf 't'
tavern = { bonus := 20 } (atDoorOf 'p')

||| On the world map, at the gate of the town.
townGate : Game
townGate =
  let p = maybe (MkPos 0 0) id (head' (cellsOf 'H' world))
  in { floor := worldMap, pos := p, visited := [(worldMap, p)] } start

run : List Command -> Game -> Game
run cs g = foldl (flip step) g cs

at : Pos -> Dir -> Game
at p d = { pos := p, facing := d, visited := [(0, p)] } start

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
  , check "visited cells" [(0, MkPos 1 7), (0, MkPos 0 7), (0, MkPos 0 8)]
          (run [Forward, TurnRight, Forward, TurnLeft, TurnLeft, TurnLeft, Forward] start).visited
  ]

||| A small world of meadow: the middle column `mid`, the two beside it
||| `side`, grass beyond.
meadow : Char -> Char -> Level
meadow mid side =
  let row = pack ['M', '.', side, mid, side, '.', 'M']
  in either (const level) id (parseWorld "meadow" ([ "MMMMMMM" ] ++ replicate 5 row ++ [ "MMMMMMM" ]))

||| A small level from rows, or an empty one if they do not parse.
strip : List String -> Level
strip rows = either (const level) id (parseLevel "strip" rows)

isSide, isFront, isProp : Surface -> Bool
isSide (Side _ _ _ _) = True
isSide _ = False
isFront (Front _ _ _ _) = True
isFront _ = False
isProp (Prop _ _ _) = True
isProp _ = False

||| The 256-colour indexes a colour takes over one 4 x 4 dither tile.
tile : (Int, Int, Int) -> List Bits8
tile (r, g, b) = [ index (adaptAt Ansi256 x y (RGB (cast r) (cast g) (cast b))) | y <- the (List Int) [0 .. 3], x <- the (List Int) [0 .. 3] ]
  where
    index : Color -> Bits8
    index (Indexed n) = n
    index _ = 0

||| The mean colour of a tile.
mean : List Bits8 -> (Int, Int, Int)
mean ns =
  let cs = map indexRGB ns
      k = max 1 (cast (length cs))
  in (sum (map fst cs) `div` k, sum (map (fst . snd) cs) `div` k, sum (map (snd . snd) cs) `div` k)

||| `[0 .. n]`.
natsTo : Nat -> List Nat
natsTo Z = [Z]
natsTo (S k) = natsTo k ++ [S k]

||| Whether a white cloud shows anywhere in the upper sky, whichever way
||| the party faces.
cloudy : Phase -> Bool
cloudy ph = any white [(h, x, y) | h <- [0, 1, 2, 3], x <- map cast (natsTo 47), y <- [2, 3, 4, 5, 6, 7, 8]]
  where
    white : (Int, Int, Int) -> Bool
    white (h, x, y) = surfaceColorAt ({ phase := ph, heading := h } plainLight) x y Sky == RGB 240 244 252

||| Every number no greater than the one before.
falling : List Int -> Bool
falling (a :: b :: rest) = b <= a && falling (b :: rest)
falling _ = True

||| The courses of bricks (v / 16) down the middle of a stone wall `n`
||| cells ahead.
frontCourses : Nat -> List Int
frontCourses n =
  let bands = replicate n (rockBand Open Wall Wall Wall Wall) ++ [rockBand Wall Wall Wall Wall Wall]
      column = map (\row => maybe Void id (getAt 24 row)) (pixelRows baseView bands)
  in nub (mapMaybe course column)
  where
    course : Surface -> Maybe Int
    course (Front _ _ Face s) = Just (s.v `div` 16)
    course _ = Nothing

||| Meadow at `dist` sixteenths of a cell, by day, too far for its speckle.
groundAt : Int -> Color
groundAt d = surfaceColorAt plainLight 0 30 (Floor 0 Meadow (MkSpot 0 0 d 64 64))

||| How much bluer than red a colour is.
blueness : Color -> Int
blueness (RGB r _ b) = cast b - cast r
blueness _ = 0

viewTests : List Result
viewTests =
  [ check "bands facing north"
      [ rockBand Open Wall Open Wall Wall
      , rockBand Wall Wall Open Wall Wall
      , rockBand Open Wall Open Wall Open
      , rockBand Open Wall Wall Wall Wall ]
      (viewBands viewDepth level (MkPos 0 8) North)
  , check "bands facing east"
      [ rockBand Open Open Wall Open Wall
      , rockBand Open Wall Wall Open Wall
      , rockBand Open Wall Wall Open Wall
      , rockBand Open Wall Wall Open Wall ]
      (viewBands viewDepth level (MkPos 0 8) East)
  , check "view size" (cast viewH, replicate (cast viewH) (cast viewW))
          (length (asciiView baseView []), map length (asciiView baseView []))
  , check "a click on a guide names the key of the word clicked"
          [Just "f", Just "f", Just "f", Nothing, Just "p", Just "BS", Just "?"]
          (map (\x => map keyName (keyAt x "f 戦う  p 防御  c 呪文  i 道具  r 逃げる  BS 取消  ? 操作説明")) [0, 1, 3, 6, 10, 42, 51])
  , check "a key run into its label is found, two keys at once are not"
          [Nothing, Just "Enter", Just "c", Just "m"]
          (map (\x => map keyName (keyAt x "w/s前後 a/d旋回 Enter調べる・入る cキャンプ m履歴 ?操作説明")) [1, 20, 36, 45])
  , check "in English a word of the label points back at its key" [Just "c", Just "Enter", Nothing]
          (map (\x => map keyName (keyAt x "wasd move Enter look/enter c camp m log ? keys")) [29, 18, 2])
  , check "the smallest terminal gets the base view" (MkViewSize 48 40, 11) (screenFor 80 24)
  , check "a larger terminal gets a larger view, as wide as its height allows" (MkViewSize 86 72, 27) (screenFor 120 40)
  , check "a wide but low terminal keeps the view's shape" (MkViewSize 67 56) (fst (screenFor 200 32))
  , check "a terminal smaller than the smallest still gets the base view" (MkViewSize 48 40) (fst (screenFor 70 20))
  , check "a larger view is drawn at its size" (72, replicate 72 86)
          (let p = asciiView (MkViewSize 86 72) [] in (length p, map length p))
  , check "and is as symmetric as the base view"
          True (let p = asciiView (MkViewSize 86 72) (replicate 4 (rockBand Open Wall Wall Wall Wall))
                in map (pack . reverse . unpack) p == p)
  , check "a larger view draws each row of the base view at its scaled place"
          (let p = asciiView baseView (replicate 4 (rockBand Open Wall Wall Wall Wall))
           in map (\y => getAt 24 (unpack (fromMaybe "" (getAt y p)))) [0, 10, 20, 30, 39])
          (let p = asciiView (MkViewSize 96 80) (replicate 4 (rockBand Open Wall Wall Wall Wall))
           in map (\y => getAt 48 (unpack (fromMaybe "" (getAt y p)))) [0, 20, 40, 60, 79])
  , check "base and scaled coordinates round-trip at the base size" [0, 17, 47]
          (map (\x => baseX baseView (scaleX baseView x)) [0, 17, 47])
  , check "the frame follows the size of the view"
          (Nothing, True, True) (frameAtIn (MkViewSize 86 72) 47 39, isJust (frameAtIn (MkViewSize 86 72) 85 10), isJust (frameAtIn (MkViewSize 86 72) 10 71))
  , check "monsters are placed at the base layout scaled" [(16, 12, 64)]
          (map (\p => (p.left, p.top, p.side)) (battleLayoutIn (MkViewSize 96 80) [sprite Slime]))
  , check "a taller automap reaches farther north and south" (True, True)
          (let q = MkPos start.pos.x (start.pos.y - 4)
               g = { visited $= ((start.floor, q) ::) } start
           in (length (automapIn 27 g) > length (automap g), length (automapIn 11 g) == length (automap g)))
  , check "picture is left-right symmetric in a closed corridor"
          True (let p = asciiView baseView (replicate 4 (rockBand Open Wall Wall Wall Wall))
                in map (pack . reverse . unpack) p == p)
  , check "a chest two cells ahead is drawn in band 2" [(2, Chest)]
          (propsAhead 4 (strip ["+-+-+-+-+", "|. . $ .|", "+-+-+-+-+"]) (MkPos 0 0) East)
  , check "but not behind a wall" []
          (propsAhead 4 (strip ["+-+-+-+-+", "|. .|$ .|", "+-+-+-+-+"]) (MkPos 0 0) East)
  , check "nor on the party's own cell" []
          (propsAhead 4 (strip ["+-+-+-+-+", "|$ . . .|", "+-+-+-+-+"]) (MkPos 0 0) East)
  , check "stairs are drawn and traps are not" [(2, DownStairs), (3, UpStairs)]
          (propsAhead 4 (strip ["+-+-+-+-+", "|. ^ > <|", "+-+-+-+-+"]) (MkPos 0 0) East)
  , check "a thing shows only in front of what is behind it" (True, True, True)
      (let bands = [rockBand Open Wall Wall Wall Wall, rockBand Wall Wall Wall Wall Wall]
           block = replicate 16 (replicate 16 'b')
           far = pixelRowsScene baseView bands [MkStanding (MkPlaced block 0 0 48) 40 True] []
           near = pixelRowsScene baseView bands [MkStanding (MkPlaced block 0 0 48) 4 True] []
           at = \rows, x, y => maybe Void id (getAt y rows >>= getAt x)
       in (isSide (at far 2 20), isFront (at far 24 20), isProp (at near 24 20)))
  , check "torches hang on every other cell, fixed to the walls" ([True, False, True, False], [False, True, False, True])
          (let lt = siteLight Day (Just Labyrinth) in
           (map (torchAt lt) [0, 1, 2, 3], map (torchAt ({ parity := 1 } lt)) [0, 1, 2, 3]))
  , check "a step forward brings the torch one band nearer" True
          (let lt = siteLight Day (Just Labyrinth) in torchAt ({ parity := 1 } lt) 1 == torchAt lt 2)
  , check "there are no torches in the ice" False (any (torchAt (siteLight Day (Just IceCave))) [0, 1, 2, 3])
  , check "a flame is as bright far away as near" True
          (let lt = siteLight Day (Just Labyrinth)
               flame = \d => surfaceColorAt lt 0 0 (Side d StoneWall Face (MkSpot 32 18 (16 * cast d + 8) 4 4))
           in flame 0 == flame 2)
  , check "house windows are lit at night, as bright far away as near, and dark by day" (True, True)
          (let window = \ph, d => surfaceColorAt ({ phase := ph } plainLight) 0 0 (Front d Building Face (MkSpot 8 30 (16 * cast d + 16) 2 2))
           in (window Night 0 == window Night 2 && window Night 0 == RGB 252 212 120, window Day 0 /= window Night 0))
  , check "the far mountains turn with the party" True
          (let row = \h => map (\x => surfaceColorAt ({ heading := h } plainLight) x 17 Sky) (map cast (natsTo 47))
           in row 0 /= row 1)
  , check "clouds by day, none at night" (True, False)
          (cloudy Day, cloudy Night)
  , check "trees stand on the grass cells their place picks, beside or ahead" [(1, Just True), (2, Nothing), (3, Just False)]
          (treesAhead 4 [] (meadow '.' '.') (MkPos 3 5) North)
  , check "but not on the road, nor indoors" ([], [])
          (treesAhead 4 [] (meadow '#' '#') (MkPos 3 5) North, treesAhead 4 [] level (MkPos 0 8) North)
  , check "nor on an entrance" [(3, Just False)]
          (treesAhead 4 [MkPos 2 4, MkPos 3 3] (meadow '.' '.') (MkPos 3 5) North)
  , check "light never grows with distance, indoors or out" (True, True)
          (let ds = map cast (natsTo 100)
           in (falling (map (lightAlong True) ds), falling (map (lightAlong False) ds)))
  , check "a wall shows its four courses of bricks from one cell away and from two" ([0, 1, 2, 3], [0, 1, 2, 3])
          (frontCourses 1, frontCourses 2)
  , check "far ground fades into the blue of the sky" True
          (blueness (groundAt 60) > blueness (groundAt 4))
  , check "beyond the light a dungeon is the colour of its gloom" (RGB 40 8 0)
          (surfaceColorAt (siteLight Day (Just Volcano)) 0 0 Void)
  , check "automap marks the player" [(14, 5, '^')]
          (map (\(x, y, c, _) => (x, y, c)) (filter isPlayer (automap start)))
  , check "outdoors the automap marks the player in the right half of its cell" [(14, 5, '^')]
          (map (\(x, y, c, _) => (x, y, c)) (filter isPlayer (automap town)))
  , check "outdoors a cell next to the party is drawn whole, two columns wide"
          [(13, 4, '"'), (14, 4, '"')]
          (map (\(x, y, c, _) => (x, y, c)) (filter (\(_, y, _, _) => y == 4) (automap townGate)))
  , check "the town gate is marked on the world map" [(13, 5, 'H'), (14, 5, 'H')]
          (map (\(x, y, c, _) => (x, y, c)) (filter (\(_, _, c, _) => c == 'H') (automap townGate)))
  , check "the doors of the town are marked" [True, True, True, True]
          (map (\(c, k) => let p = maybe (MkPos 0 0) id (head' (cellsOf c townRows))
                           in any (\(_, _, l, _) => l == k) (automap ({ pos := p, visited := [(townMap, p)] } town)))
               [('i', 'I'), ('s', 'S'), ('t', 'T'), ('p', 'P')])
  ]

||| Cells reachable from `p` through edges that are not walls.
reachableBy : (Edge -> Bool) -> Level -> Pos -> List Pos
reachableBy passable lv p = go (lv.width * lv.height) [p] [p]
  where
    next : Pos -> List Pos
    next q = [ offset d q | d <- [North, East, South, West]
                          , passable (edgeAt lv q d), inside lv (offset d q) ]

    go : Nat -> (seen, frontier : List Pos) -> List Pos
    go Z seen _ = seen
    go _ seen [] = seen
    go (S k) seen frontier =
      let new = nub (filter (\q => not (elem q seen)) (concatMap next frontier))
      in go k (seen ++ new) new

||| Locks count as open: the party can always find the key.
reachable : Level -> Pos -> List Pos
reachable = reachableBy (/= Wall)

withoutLocks : Level -> Pos -> List Pos
withoutLocks = reachableBy (\e => e /= Wall && e /= Locked)

layoutTests : List Result
layoutTests =
  [ check "every cell of floor1 is reachable" (level.width * level.height)
          (length (reachable level (MkPos 0 8))) ]

||| `n` draws of `f`, threading the generator.
draws : Nat -> (Rng -> (a, Rng)) -> Rng -> List a
draws Z _ _ = []
draws (S k) f g = let (v, g') = f g in v :: draws k f g'

rngTests : List Result
rngTests =
  [ check "same seed, same numbers" (draws 5 next64 (fromSeed 42)) (draws 5 next64 (fromSeed 42))
  , check "different seeds differ" False (draws 5 next64 (fromSeed 1) == draws 5 next64 (fromSeed 2))
  , check "uniform stays in range" True (all (< 6) (draws 500 (uniform 6) (fromSeed 7)))
  , check "uniform reaches both ends" True
      (let vs = draws 500 (uniform 6) (fromSeed 7) in elem 0 vs && elem 5 vs)
  , check "uniform 0 is 0" [0, 0, 0] (draws 3 (uniform 0) (fromSeed 7))
  , check "2d4+1 stays in 3..9" True
      (all (\v => v >= 3 && v <= 9) (draws 500 (roll (MkDice 2 4 1)) (fromSeed 9)))
  ]

kill : Nat -> List Character -> List Character
kill i = updateAt i ({ hp := 0 })

poison, paralyse : Nat -> Game -> Game
poison i = { party $= updateAt i ({ poisoned := True }) }
paralyse i = { party $= updateAt i ({ paralyzed := True }) }

partyTests : List Result
partyTests =
  [ check "front row is the first three" [0, 1, 2] (frontRow (startingParty names))
  , check "front row skips the dead" [0, 2, 3] (frontRow (kill 1 (startingParty names)))
  , check "casters start with SP" [0, 0, 2, 0, 2, 2] (map (.sp) (startingParty names))
  , check "no level below the threshold" 1
      (let (c, _, _) = gainXp 59 (plainCharacter "a" Fighter 1 10 10 0 0) (fromSeed 1) in c.level)
  , check "several levels at once" (4, [LevelUp "a" 2, LevelUp "a" 3, LevelUp "a" 4])
      (let (c, ns, _) = gainXp 300 (plainCharacter "a" Fighter 1 10 10 0 0) (fromSeed 1)
       in (c.level, filter (\n => case n of
                                    LevelUp _ _ => True
                                    _ => False) ns))
  , check "a level raises max HP" True
      (let (c, _, _) = gainXp 60 (plainCharacter "a" Fighter 1 10 10 0 0) (fromSeed 1) in c.maxHp > 10)
  , check "rest does not raise the dead" 0 (restFor 4 True (plainCharacter "a" Fighter 1 0 10 0 0)).hp
  , check "rest heals and refills SP" (8, 2) (let c = restFor 4 True (plainCharacter "a" Priest 1 1 8 0 0) in (c.hp, c.sp))
  ]

fighting : Battle -> Game -> Game
fighting b = { mode := Fighting b }

isFighting : Game -> Bool
isFighting g = case g.mode of { Fighting _ => True; _ => False }

isDefeated : Game -> Bool
isDefeated g = case g.mode of { Defeated => True; _ => False }

ordersOf : Game -> List Order
ordersOf g = maybe [] (.orders) (inBattle g)

||| Keep giving the same order until the battle ends, at most `n` commands.
untilOver : Nat -> Command -> Game -> Game
untilOver Z _ g = g
untilOver (S k) c g = if isFighting g then untilOver k c (step c g) else g

||| One round of orders: the front row fights, the back row parries.  An
||| order a member may not give is ignored, so this also works after deaths.
roundCmds : List Command
roundCmds = [Give (Fight 0), Give (Fight 0), Give (Fight 0), Give Parry, Give Parry, Give Parry]

untilWon : Nat -> Game -> Game
untilWon Z g = g
untilWon (S k) g = if isFighting g then untilWon k (foldl (\h, c => if isFighting h then step c h else h) g roundCmds) else g

seeds : List Bits64
seeds = [1 .. 30]

weakParty : List Character
weakParty = plainCharacter "z" Fighter 1 1 1 0 0 :: map ({ hp := 0 }) (drop 1 (startingParty names))

||| Run the battle for every seed; among those that end in a victory (not
||| in flight or a wipe), check the property.  Returns (some battle was won,
||| every won battle passed).
wonAll : (Bits64 -> Game) -> (Game -> Bool) -> (Bool, Bool)
wonAll run prop =
  let won = filter (\g => not (isFighting g) && not (isDefeated g) && any isVictory g.notes) (map run seeds)
  in (not (null won), all prop won)
  where
    isVictory : Note -> Bool
    isVictory (Victory _ _) = True
    isVictory _ = False

||| One round in which the front row fights group `j` and the back row parries.
fightGroup : Nat -> Game -> Game
fightGroup j g = foldl (\acc, o => step (Give o) acc) g
                   [Fight j, Fight j, Fight j, Parry, Parry, Parry]

groupHps : Game -> List (List Int)
groupHps g = maybe [] (map (.hp) . (.groups)) (inBattle g)

groupTests : List Result
groupTests =
  [ check "a battle has a group for each kind" [Slime, Kobold]
      (map (.kind) (fst (startBattle [Slime, Kobold] (fromSeed 1))).groups)
  , check "fighting a group leaves the others alone" True
      (all (\s => let g = fightGroup 1 (fighting (MkBattle [MkGroup Slime [99] [], MkGroup Ogre [999] []] [] 1 [] noBoons)
                                                 ({ rng := fromSeed s } start))
                  in take 1 (groupHps g) == [[99]]) seeds)
  , check "an order at a fallen group strikes another" True
      (any (\s => let g = fightGroup 0 (fighting (MkBattle [MkGroup Slime [0] [], MkGroup Ogre [999] []] [] 1 [] noBoons)
                                                 ({ rng := fromSeed s } start))
                  in groupHps g /= [[0], [999]]) seeds)
  , check "every group pays out" (True, True)
      (wonAll (\s => untilWon 5 (fighting (MkBattle [MkGroup Slime [1] [], MkGroup Slime [1] []] [] 1 [] noBoons)
                                          ({ rng := fromSeed s } start)))
              (\g => g.gold == 6))
  , check "a new party sets out with 200 gold" 200 (newGame dun names 1).gold
  , check "no monster waits within two steps of a way into town" (True, True)
      (let ways = mapMaybe (\((f, q), (t, _)) => if isJust (townOf dun t) then Just (f, q) else Nothing) dun.links
       in (not (null ways), all (\(f, q) => nearTown ({ floor := f, pos := q } start)) ways))
  , check "the monsters come back farther out" False (nearTown start)
  , check "a step out of town never meets monsters" True
      (let ways = mapMaybe (\((f, q), (t, _)) => if isJust (townOf dun t) && isNothing (townOf dun f) then Just (f, q) else Nothing) dun.links
       in all (\s => all (\(f, q) => isNothing (inBattle (step Forward ({ floor := f, pos := q, encounterRate := 1, rng := fromSeed s } start)))) ways) seeds)
  , check "some encounters bring more than one group" True
      (any (\s => case inBattle (step Forward ({ encounterRate := 1, rng := fromSeed s } start)) of
                    Just b => length b.groups > 1
                    Nothing => False) seeds)
  , check "groups after the first come at their smallest" [2, 1]
      (map (length . (.hp)) (drop 1 (fst (startBattle [Slime, GiantRat, Kobold] (fromSeed 1))).groups))
  , check "the groups of an encounter are of different kinds" True
      (all (\s => case inBattle (step Forward ({ encounterRate := 1, rng := fromSeed s } start)) of
                    Just b => let ks = map (.kind) b.groups in length (nub ks) == length ks
                    Nothing => True) seeds)
  , check "the picture is of the first group standing" (Just Kobold)
      (frontKind [MkGroup Slime [0] [], MkGroup Kobold [3] []])
  , check "fighting with two groups standing asks which" (Left (FoeTarget 0 Nothing))
      (fightChoice (fighting (MkBattle [MkGroup Slime [3] [], MkGroup Kobold [3] []] [] 1 [] noBoons) start) 0)
  , check "fighting with one group standing goes straight at it" (Right (Give (Fight 1)))
      (fightChoice (fighting (MkBattle [MkGroup Slime [0] [], MkGroup Kobold [3] []] [] 1 [] noBoons) start) 0)
  , check "the group menu counts only groups standing" (Just (Core (Give (Fight 2))), NoMenu)
      (pick (fighting (MkBattle [MkGroup Slime [0] [], MkGroup Bat [2] [], MkGroup Kobold [3] []] [] 1 [] noBoons) start)
            (FoeTarget 0 Nothing) 1)
  , check "a fire bolt asks which group" (Nothing, FoeTarget 5 (Just FireBolt))
      (pick (fighting (MkBattle [MkGroup Slime [3] [], MkGroup Kobold [3] []] [] 1 [] noBoons) start) (SpellMenu 5) 0)
  , check "back from the group menu of a spell is the spell menu" (SpellMenu 5)
      (back (fighting (MkBattle [MkGroup Slime [3] [], MkGroup Kobold [3] []] [] 1 [] noBoons) start) (FoeTarget 5 (Just FireBolt)))
  , check "several groups are counted in the encounter" "2 つの群れが現れた！"
      ((catalog Japanese).noteText (Encounter [(Slime, 2), (Kobold, 1)]))
  ]

battleTests : List Result
battleTests =
  [ check "no encounter at rate 0" False (isFighting (run [Forward] start))
  , check "certain encounter at rate 1" True (isFighting (step Forward ({ encounterRate := 1 } start)))
  , check "encounter is noted" True
      (case (step Forward ({ encounterRate := 1 } start)).notes of
         (Encounter gs :: _) => not (null gs) && all (\(_, n) => n > 0) gs
         _ => False)
  , check "no encounter in the town" False
      (isFighting (step Forward ({ encounterRate := 1 } town)))
  , check "moving is ignored in battle" (MkPos 0 8)
      (step Forward (fighting (MkBattle [MkGroup Slime [5] []] [] 1 [] noBoons) start)).pos
  , check "back row cannot fight" [Fight 0, Fight 0, Fight 0]
      (ordersOf (step (Give (Fight 0)) (fighting (MkBattle [MkGroup Slime [5] []] [Fight 0, Fight 0, Fight 0] 1 [] noBoons) start)))
  , check "a fighter cannot cast" [] (ordersOf (step (Give (Cast Heal (Just 0))) (fighting (MkBattle [MkGroup Slime [5] []] [] 1 [] noBoons) start)))
  , check "a priest can cast a heal" [Fight 0, Fight 0, Cast Heal (Just 0)]
      (ordersOf (step (Give (Cast Heal (Just 0))) (fighting (MkBattle [MkGroup Slime [5] []] [Fight 0, Fight 0] 1 [] noBoons) start)))
  , check "a priest knows no fire bolt" [Fight 0, Fight 0]
      (ordersOf (step (Give (Cast FireBolt Nothing)) (fighting (MkBattle [MkGroup Slime [5] []] [Fight 0, Fight 0] 1 [] noBoons) start)))
  , check "a heal needs a living target" [Fight 0, Fight 0]
      (ordersOf (step (Give (Cast Heal (Just 0))) (fighting (MkBattle [MkGroup Slime [5] []] [Fight 0, Fight 0] 1 [] noBoons) ({ party $= kill 0 } start))))
  , check "undo takes back an order" [Fight 0]
      (ordersOf (step Undo (fighting (MkBattle [MkGroup Slime [5] []] [Fight 0, Fight 0] 1 [] noBoons) start)))
  , check "with member 2 down, member 4 joins the front and may fight" ([Fight 0, Fight 0, Fight 0], Just 4)
      (let g = foldl (flip step) (fighting (MkBattle [MkGroup Skeleton [99] []] [] 1 [] noBoons) ({ party $= kill 1 } start))
                     (replicate 4 (Give (Fight 0)))
       in (ordersOf g, inBattle g >>= chooser g.party))
  , check "six orders resolve a round" True
      (let g = foldl (flip step) (fighting (MkBattle [MkGroup Skeleton [99] []] [] 1 [] noBoons) start) (replicate 6 (Give Parry))
       in maybe False (\b => b.round == 2 && null b.orders) (inBattle g))
  , check "every won battle against one slime pays 3 gold" (True, True)
      (wonAll (\s => untilWon 5 (fighting (MkBattle [MkGroup Slime [1] []] [] 1 [] noBoons) ({ rng := fromSeed s } start))) (\g => g.gold == 3))
  , check "victory shares experience among the survivors only" (True, True)
      (wonAll (\s => untilWon 5 (fighting (MkBattle [MkGroup Skeleton [1, 1] []] [] 1 [] noBoons)
                                  ({ rng := fromSeed s, party $= kill 1 . kill 3 } start)))
              (\g => let living = filter alive g.party
                         share = cast {to = Nat} (50 `div` cast {to = Integer} (length living))
                     in all (\c => c.xp == share) living
                        && all (\c => c.xp == 0) (filter (not . alive) g.party)
                        && length living <= 4))
  , check "a lone weak fighter is wiped out" True
      (any (\s => isDefeated (untilOver 50 (Give Parry)
                     (fighting (MkBattle [MkGroup Skeleton [99, 99] []] [] 1 [] noBoons) ({ rng := fromSeed s, party := weakParty } start)))) seeds)
  , check "a wipe is noted" True
      (any (\s => let g = untilOver 50 (Give Parry)
                         (fighting (MkBattle [MkGroup Skeleton [99, 99] []] [] 1 [] noBoons) ({ rng := fromSeed s, party := weakParty } start))
                  in isDefeated g && take 1 g.notes == [Wiped]) seeds)
  , check "restart after a wipe" True
      (let g = step Restart ({ mode := Defeated, party := weakParty, pos := MkPos 3 3 } start)
       in not (isDefeated g) && (g.floor, g.pos) == dun.town
          && map (\c => (c.name, c.hp, c.level)) g.party == map (\c => (c.name, startHp c.cls, the Nat 1)) weakParty)
  , check "restart remakes the waiting characters at level 1 too" [("リナ", 1)]
      (map (\c => (c.name, c.level)) (step Restart ({ mode := Defeated, roster := [{ level := 4 } (recruit "リナ" Mage)] } start)).roster)
  , check "running away works in some seed" True
      (any (\s => let g = step Run (fighting (MkBattle [MkGroup Skeleton [99] []] [] 1 [] noBoons) ({ rng := fromSeed s } start))
                  in not (isFighting g) && take 1 g.notes == [Escaped]) seeds)
  , check "a failed escape cancels the orders and gives the monsters a round" True
      (let gs = map (\s => step Run (fighting (MkBattle [MkGroup Skeleton [99] []] [Fight 0, Fight 0] 1 [] noBoons) ({ rng := fromSeed s } start))) seeds
           failed = filter isFighting gs
       in not (null failed)
          && all (\g => elem NoEscape g.notes
                        && maybe False (\b => b.round == 2 && null b.orders && map (.hp) b.groups == [[99]]) (inBattle g)
                        && all (\n => case n of { Hit _ _ _ => False; _ => True }) g.notes) failed)
  , check "same seed, same battle"
      (map show (untilWon 30 (fighting (MkBattle [MkGroup Kobold [9, 9] []] [] 1 [] noBoons) ({ rng := fromSeed 5 } start))).notes)
      (map show (untilWon 30 (fighting (MkBattle [MkGroup Kobold [9, 9] []] [] 1 [] noBoons) ({ rng := fromSeed 5 } start))).notes)
  , check "the inn is only at its door" [NotHere Inn] (step (Lodge Suite) ({ gold := 1000 } town)).notes
  , check "the suite heals the living for 120 G each" (map (.maxHp) (startingParty names), 280)
      (let g = step (Lodge Suite) ({ gold := 1000, party $= updateAt 0 ({ hp := 1 }) } inn) in (map (.hp) g.party, g.gold))
  , check "the dead do not pay and stay dead" (0, 400)
      (let g = step (Lodge Suite) ({ gold := 1000, party $= kill 0 } inn) in (maybe 1 (.hp) (memberAt 0 g.party), g.gold))
  , check "no gold, no bed" ([TooPoor 60], 1)
      (let g = step (Lodge Cot) ({ gold := 10, party $= updateAt 0 ({ hp := 1 }) } inn) in (g.notes, maybe 0 (.hp) (memberAt 0 g.party)))
  , check "the stables are free and give back SP, not HP" (Just (1, 2), 10, [Lodged Stables 0])
      (let g = step (Lodge Stables) ({ gold := 10, party $= updateAt 4 ({ hp := 1, sp := 0 }) } inn)
       in (map (\c => (c.hp, c.sp)) (memberAt 4 g.party), g.gold, take 1 g.notes))
  , check "each better room gives back a quarter more HP" [4, 8, 12, 16, 16]
      (map (\r => maybe 0 (.hp) (memberAt 0 (step (Lodge r) ({ gold := 1000, party $= updateAt 0 ({ maxHp := 16, hp := 4 }) } inn)).party))
           allRooms)
  , check "a cot gives back at least 1 HP" (Just 2)
      (map (.hp) (memberAt 0 (step (Lodge Cot) ({ gold := 1000, party $= updateAt 0 ({ maxHp := 3, hp := 1 }) } inn)).party))
  , check "no room heals past the most HP" (Just 16)
      (map (.hp) (memberAt 0 (step (Lodge Private) ({ gold := 1000, party $= updateAt 0 ({ maxHp := 16, hp := 10 }) } inn)).party))
  , check "the rooms cost 0, 60, 180, 360 and 720 G for six" [0, 60, 180, 360, 720] (map (\r => innCost r inn) allRooms)
  , check "a level adds SP without refilling it" (2, 1)
      (let (c, _, _) = gainXp 60 (plainCharacter "a" Priest 1 8 8 0 0) (fromSeed 1) in (c.level, c.sp))
  , check "every sprite is 16 x 16" True
      (all (\k => length (sprite k) == 16 && all (\r => length r == 16) (sprite k))
           [Slime, GiantRat, Kobold, Skeleton, Bat, Zombie, Ogre, Wraith, Troll, Salamander, DarkMage, Dragon])
  ]

floorAt : Nat -> Level
floorAt f = maybe emptyLevel id (memberAt f dun.floors)

chestCells : Nat -> List (Nat, Pos)
chestCells f = map (\p => (f, p)) (findAll Chest (floorAt f))

sameSet : Eq a => List a -> List a -> Bool
sameSet xs ys = all (\x => elem x ys) xs && all (\y => elem y xs) ys && length xs == length ys

dungeonTests : List Result
dungeonTests =
  [ check "the dungeon parses" True (isRight dungeon)
  , check "44 maps: the labyrinth, the world, the temple, eight towns, the deep floors, the twelve new dungeons" 44 (length dun.floors)
  , check "every map has its place and its monsters" (44, 44) (length dun.places, length dun.monsters)
  , check "every floor is fully reachable" [True, True, True, True, True]
      (map (\f => let lv = floorAt f
                      from = maybe (MkPos 0 0) id (head' (findAll UpStairs lv))
                   in length (reachable lv from) == lv.width * lv.height) [0, 1, 2, labyrinthB4, labyrinthB5])
  , check "the entrance is the only up stairs of B1" [MkPos 0 8] (findAll UpStairs (floorAt 0))
  , check "stairs line up between floors" [True, True]
      (map (\f => findAll DownStairs (floorAt f) == findAll UpStairs (floorAt (S f))
                   && length (findAll DownStairs (floorAt f)) == 1) [0, 1])
  , check "the key is reachable without a lock" True
      (elem (MkPos 3 2) (withoutLocks (floorAt 0) (MkPos 0 8)))
  , check "only the way down on B2 is behind the lock" [MkPos 0 8, MkPos 0 9]
      (let lv = floorAt 1
           free = withoutLocks lv (MkPos 9 0)
       in [ p | p <- reachable lv (MkPos 9 0), not (elem p free) ])
  , check "the orb chest is reachable" True (elem (MkPos 9 0) (reachable (floorAt 2) (MkPos 0 9)))
  , check "chest cells match the chest table" True
      (sameSet (concatMap chestCells ([0, 1, 2, 4, 5, labyrinthB4, labyrinthB5] ++ [13 .. 33] ++ [36 .. 40] ++ [42, 43])) (map (\(f, p, _) => (f, p)) dun.chests))
  ]

||| Every map and cell the party can walk to from the town, through
||| stairs and entrances (locks count as open).
reachedFrom : List (Nat, Pos) -> List (Nat, Pos)

everywhere : List (Nat, Pos)
everywhere = reachedFrom [dun.town]

||| Every map and cell walked to from the jail's cell.
jailed : List (Nat, Pos)
jailed = reachedFrom (maybe [] (\c => [c]) (jailCell dun))

-- Every map and cell the party can walk to from these.
reachedFrom starts = go 200 starts []
  where
    go : Nat -> List (Nat, Pos) -> List (Nat, Pos) -> List (Nat, Pos)
    go Z _ seen = seen
    go _ [] seen = seen
    go (S k) ((f, p) :: todo) seen =
      if elem (f, p) seen then go k todo seen else
      let cells = map (\q => (f, q)) (reachable (floorAt f) p)
          outs = mapMaybe (\(g, q) => linkFrom dun g q) cells
      in go k (todo ++ outs) (seen ++ cells)

linkTests : List Result
linkTests =
  [ check "every link goes both ways but the jail's way out" [42]
      (map (fst . fst) (filter (\(a, b) => lookup b dun.links /= Just a) dun.links))
  , check "every link lands inside its map" True
      (all (\(_, (f, p)) => f < length dun.floors && inside (floorAt f) p) dun.links)
  , check "each dungeon is linked to the world once" [1, 1]
      (map (\f => length (filter (\((g, _), (h, _)) => g == worldMap && h == f) dun.links)) [labyrinthB1, templeB1])
  , check "every chest can be reached from the town, or from the jail's cell" True
      (all (\(f, p, _) => elem (f, p) everywhere || elem (f, p) jailed) dun.chests)
  , check "the jail is reached only from its cell, and leads out to the world" (False, True, True)
      (any (\(f, _) => f >= 42) everywhere, all (\f => elem f (map fst jailed)) [42, 43], elem worldMap (map fst jailed))
  , check "every map can be reached from the town" [0 .. 41]
      (sort (nub (map fst everywhere)))
  , check "the town is paved and has no monsters" (townMap, Cobble, Town Linden, [])
      (fst dun.town, groundAt (floorAt townMap) (snd dun.town), placeOf dun townMap, monstersOn dun townMap)
  , check "a new game starts in the town" dun.town (let g = newGame dun names 1 in (g.floor, g.pos))
  , check "stepping up to a door says so" [AtDoor Shop]
      (take 1 (step Forward ({ pos := MkPos 16 2, facing := North } town)).notes)
  , check "the door is named" "商店の入口だ。Enter で入る。" ((catalog Japanese).noteText (AtDoor Shop))
  , check "the town has its four doors" [Just Inn, Just Shop, Just Chapel, Just Tavern]
      (map (\c => map (facilityAt dun townMap) (head' (cellsOf c townRows)) >>= id) (unpack "istp"))
  , check "every door of the town is reached from the gate" True
      (all (\((f, p), _) => elem (f, p) everywhere) dun.facilities)
  , check "the new terrain compares equal to itself" (True, True) (Cobble == Cobble, Building == Building)
  , check "the temple meets temple monsters" [Skeleton, Zombie, Ogre] (monstersOn dun (S templeB1))
  , check "the places are named" [Depth Labyrinth 0, Overworld, Depth Temple 1]
      (map (placeOf dun) [0, worldMap, S templeB1])
  , check "the temple entrance leads out to its gate on the world map" (Just (worldMap, cellsOf '2' world))
      (map (\(f, p) => (f, [p])) (linkFrom dun templeB1 (MkPos 0 5)))
  ]

onFloor : Nat -> Pos -> Dir -> Game
onFloor f p d = { floor := f, pos := p, facing := d, visited := [(f, p)] } start

isMode : Game -> String
isMode g = case g.mode of
  Exploring => "Exploring"
  Fighting _ => "Fighting"
  Defeated => "Defeated"
  Triumph => "Triumph"
  Raided => "Raided"

noThief : List Character -> List Character
noThief = kill 3

exploreTests : List Result
exploreTests =
  [ check "down the stairs" (1, MkPos 9 0, [Entered (Depth Labyrinth 1)])
      (let g = step Interact (onFloor 0 (MkPos 9 0) North) in (g.floor, g.pos, g.notes))
  , check "up the stairs" (0, MkPos 9 0) (let g = step Interact (onFloor 1 (MkPos 9 0) North) in (g.floor, g.pos))
  , check "the entrance stairs lead outside" (worldMap, linkFrom dun 0 (MkPos 0 8))
      (let g = step Interact start in (g.floor, Just (g.floor, g.pos)))
  , check "a lock stops a party without the key" (MkPos 0 7, [LockedDoor])
      (let g = step Forward (onFloor 1 (MkPos 0 7) South) in (g.pos, g.notes))
  , check "the key opens the lock" (MkPos 0 8, [Unlocked])
      (let g = step Forward ({ inventory := [IronKey] } (onFloor 1 (MkPos 0 7) South)) in (g.pos, g.notes))
  , check "an opened lock is a door from both sides" (Door, Door)
      (let g = step Forward ({ inventory := [IronKey] } (onFloor 1 (MkPos 0 7) South))
       in (edgeAt (currentLevel g) (MkPos 0 8) North, edgeAt (currentLevel g) (MkPos 0 7) South))
  , check "an opened lock stays open after going up and back down" (1, Door)
      (let g1 = step Forward ({ inventory := [IronKey] } (onFloor 1 (MkPos 0 7) South))
           g2 = step Interact (step Interact ({ pos := MkPos 9 0 } g1))
       in (g2.floor, edgeAt (currentLevel g2) (MkPos 0 7) South))
  , check "the stairs record the new floor's cell as visited" True
      (elem (1, MkPos 9 0) (step Interact (onFloor 0 (MkPos 9 0) North)).visited)
  , check "a known trap shows only on its own floor" (False, True)
      (let base = { floor := 2, pos := MkPos 4 5, visited := [(2, MkPos 4 5), (2, MkPos 4 6)] } start
           traps : Game -> Bool
           traps g = any (\(_, _, _, r) => case r of { MapTrap => True; _ => False }) (automap g)
       in (traps ({ known := [(0, MkPos 4 6)] } base), traps ({ known := [(2, MkPos 4 6)] } base)))
  , check "encounters happen on B2's copy of the entrance cell" "Fighting"
      (isMode (step Forward ({ inventory := [IronKey], encounterRate := 1 } (onFloor 1 (MkPos 0 7) South))))
  , check "the key chest" ([IronKey], Plain)
      (let g = step Interact (at (MkPos 3 2) North) in (g.inventory, featureAt (currentLevel g) (MkPos 3 2)))
  , check "an opened chest is empty" [NothingHere] (take 1 (step Interact (step Interact (at (MkPos 3 2) North))).notes)
  , check "a trapped chest hurts the opener without a thief" True
      (let g = step Interact ({ party $= noThief } (at (MkPos 8 5) North))
       in g.gold == 30 && any (\n => case n of { NeedleHurt _ _ => True; _ => False }) g.notes)
  , check "a trap hurts every living member by 1 to 6 without a thief" (True, True, True)
      (let g0 = { party $= noThief } (at (MkPos 6 7) East)
           g = step Forward g0
           lost = zipWith (\a, b => a.hp - b.hp) g0.party g.party
           ok = zipWith (\c, l => if alive c then l >= 1 && l <= 6 else l == 0) g0.party lost
       in (elem TrapSprung g.notes, elem (0, MkPos 7 7) g.known, all id ok))
  , check "a trap can wipe the party" ("Defeated", True)
      (let g = step Forward ({ party := weakParty } (at (MkPos 6 7) East))
       in (isMode g, take 1 g.notes == [Wiped]))
  , check "a potion heals the most wounded" (True, [])
      (let g = step UsePotion ({ inventory := [Potion], party $= updateAt 0 ({ hp := 1 }) } start)
       in (maybe False (\c => c.hp > 1) (memberAt 0 g.party), g.inventory))
  , check "no potion" [NoPotion] (step UsePotion start).notes
  , check "the temple raises the dead to 1 HP for 50 G a level" (1, 50)
      (let g = step (Care 0) ({ gold := 100, party $= kill 0 } chapel)
       in (maybe 0 (.hp) (memberAt 0 g.party), g.gold))
  , check "no gold, no raising" (0, True)
      (let g = step (Care 0) ({ gold := 10, party $= kill 0 } chapel)
       in (maybe 1 (.hp) (memberAt 0 g.party), elem (CannotAfford "アルド" 50) g.notes))
  , check "bringing the dragon's fang into the town wins" "Triumph"
      (isMode (step Interact ({ inventory := [DragonFang] } townGate)))
  , check "the orb alone no longer wins" "Exploring"
      (isMode (step Interact ({ inventory := [Orb] } townGate)))
  , check "the world gate leads into the town" (townMap, snd dun.town, False)
      (let g = step Interact townGate in (g.floor, g.pos, isMode g == "Triumph"))
  , check "the town gate leads back out" (worldMap, townGate.pos)
      (let g = step Interact town in (g.floor, g.pos))
  , check "restart keeps the generator and the encounter rate" True
      (let g0 = { encounterRate := 7, mode := Defeated, rng := fromSeed 99 } start
           g = step Restart g0
       in g.rng == g0.rng && g.encounterRate == 7)
  , check "restart restores the floors" Chest
      (let g = step Restart ({ mode := Defeated } (step Interact (at (MkPos 3 2) North)))
       in featureAt (maybe emptyLevel id (memberAt 0 g.floors)) (MkPos 3 2))
  , check "B3 meets B3 monsters" True
      (all (\s => case inBattle (step Forward ({ encounterRate := 1, rng := fromSeed s } (onFloor 2 (MkPos 0 9) East))) of
                     Just b => all (\gr => elem gr.kind [Skeleton, Bat, Zombie, Ogre]) b.groups
                     Nothing => True) seeds)
  ]

gearTests : List Result
gearTests =
  [ check "buy at the shop" (Just 40, [Gear Mace])
      (let g = step (Buy 6) ({ gold := 100 } shop) in (Just g.gold, g.inventory))
  , check "no buying away from the shop" [NotHere Shop]
      (step (Buy 1) ({ gold := 100 } town)).notes
  , check "too poor" ([TooPoor 150], 100)
      (let g = step (Buy 9) ({ gold := 100 } shop) in (g.notes, g.gold))
  , check "the shop sells antidotes" (Just 85, [Antidote])
      (let g = step (Buy 1) ({ gold := 100 } shop) in (Just g.gold, g.inventory))
  , check "the shop buys for half the price" (Just 60, [Potion])
      (let g = step (Sell 1) ({ gold := 0, inventory := [Potion, Gear Sword] } shop) in (Just g.gold, g.inventory))
  , check "the key and the orb are not bought" [Potion]
      (sellable [IronKey, Potion, Orb, Potion])
  , check "no selling away from the shop" [NotHere Shop]
      (step (Sell 0) ({ inventory := [Potion] } town)).notes
  , check "gear taken off goes to the inventory" (Just Nothing, [Gear Leather])
      (let g = step (Unequip 0 Body) ({ party $= updateAt 0 ({ worn := Just Leather }) } start)
       in (map (.worn) (memberAt 0 g.party), g.inventory))
  , check "nothing to take off, nothing happens" []
      (step (Unequip 5 Hand) start).inventory
  , check "an antidote cures the poisoned" (Just False, [])
      (let g = step (AntidoteOn 0) ({ inventory := [Antidote] } (poison 0 start))
       in (map (.poisoned) (memberAt 0 g.party), g.inventory))
  , check "an antidote is kept when nobody needs it" [Antidote]
      (step (AntidoteOn 0) ({ inventory := [Antidote] } start)).inventory
  , check "antidotes are saved" (Just [Antidote, Potion])
      (map (.inventory) (loadText dun (saveText ({ inventory := [Antidote, Potion] } start))))
  , check "a sword makes a fighter hit harder" (5, 4)
      (let g = step (Equip Sword 0) ({ inventory := [Gear Sword] } start)
           c = maybe (plainCharacter "" Fighter 1 1 1 0 0) id (memberAt 0 g.party)
       in (attackBonus c, (damageDice c).bonus))
  , check "the old weapon goes back to the inventory" [Gear Sword]
      (let g = step (Equip Mace 0) (step (Equip Sword 0) ({ inventory := [Gear Sword, Gear Mace] } start))
       in g.inventory)
  , check "armour raises AC" 18
      (let g = step (Equip ChainMail 0) ({ inventory := [Gear ChainMail] } start)
       in maybe 0 armourClass (memberAt 0 g.party))
  , check "a mage cannot wear chain mail" ([CannotEquip "ネロ" ChainMail], [Gear ChainMail])
      (let g = step (Equip ChainMail 5) ({ inventory := [Gear ChainMail] } start) in (g.notes, g.inventory))
  , check "the dead cannot be equipped" [CannotEquip "アルド" Dagger]
      (step (Equip Dagger 0) ({ inventory := [Gear Dagger], party $= kill 0 } start)).notes
  , check "gear you do not own cannot be equipped" [CannotEquip "アルド" Sword]
      (step (Equip Sword 0) start).notes
  , check "a potion on a chosen member" (True, [])
      (let g = step (PotionOn 4) ({ inventory := [Potion], party $= updateAt 4 ({ hp := 1 }) } start)
       in (maybe False (\c => c.hp > 1) (memberAt 4 g.party), g.inventory))
  , check "no potion on the dead" [NoNeed]
      (step (PotionOn 0) ({ inventory := [Potion], party $= kill 0 } start)).notes
  ]

||| Member `i` at level `l` with `sp` spell points.
trained : Nat -> Nat -> Nat -> Game -> Game
trained i l sp = { party $= updateAt i ({ level := l, sp := sp }) }

||| One round against two tough skeletons with these orders.
spellRound : List Order -> Game -> Game
spellRound os g = foldl (\acc, o => step (Give o) acc) (fighting (MkBattle [MkGroup Skeleton [99, 99] []] [] 1 [] noBoons) g) os

diceOf : Spell -> Maybe (Nat, Nat, Int)
diceOf s = map (\d => (d.count, d.sides, d.bonus)) (blastDice s)

healedBy : Int -> Note -> Bool
healedBy n (Healed _ m) = n == m
healedBy _ _ = False

isFoeHit : Note -> Bool
isFoeHit (FoeHit _ _ _) = True
isFoeHit _ = False

isFoeHurt : Note -> Bool
isFoeHurt (FoeHurt _ _) = True
isFoeHurt _ = False

wardsOf : Game -> List (Nat, Int)
wardsOf g = maybe [] (.wards) (inBattle g)

spellTests : List Result
spellTests =
  [ check "a level 2 mage knows the sleep mist" [FireBolt, IronSkin, Sleep] (knownSpells Mage 2)
  , check "the sleep mist does nothing to the undead" (True, [[]])
      (let g = spellRound (replicate 5 Parry ++ [Cast Sleep (Just 0)]) (trained 5 2 1 start)
       in (elem (Slept Skeleton 0) g.notes, maybe [] (map (.asleep) . (.groups)) (inBattle g)))
  , check "in some seed the mist puts slimes to sleep" True
      (any (\s => let b = MkBattle [MkGroup Slime [99, 99, 99] []] [] 1 [] noBoons
                      g = foldl (\acc, o => step (Give o) acc) (fighting b ({ rng := fromSeed s } (trained 5 2 1 start)))
                                (replicate 5 Parry ++ [Cast Sleep (Just 0)])
                  in any (\n => case n of { Slept Slime k => k > 0; _ => False }) g.notes) seeds)
  , check "a sleeping monster does not attack" True
      (all (\s => let b = MkBattle [MkGroup Ogre [999] [0]] [] 1 [] noBoons
                      g = foldl (\acc, o => step (Give o) acc) (fighting b ({ rng := fromSeed s } start)) (replicate 6 Parry)
                  in not (any (\n => isFoeHit n || isPrefixOf "FoeMiss" (show n)) g.notes)) seeds)
  , check "sleepers wake some rounds and not others" (True, True)
      (let after = \s => let b = MkBattle [MkGroup Ogre [999] [0]] [] 1 [] noBoons
                             g = foldl (\acc, o => step (Give o) acc) (fighting b ({ rng := fromSeed s } start)) (replicate 6 Parry)
                         in maybe [] (map (.asleep) . (.groups)) (inBattle g)
       in (any (\s => after s == [[]]) seeds, any (\s => after s == [[0]]) seeds))
  , check "the panel counts the sleepers" "1 スライム ×3（2 体が眠り）" ((catalog Japanese).groupLine 1 Slime 3 2)
  , check "a level 1 mage knows the fire bolt" [FireBolt] (knownSpells Mage 1)
  , check "a level 4 priest knows seven prayers" [Heal, Prayer, Cure, DeepHeal, Bless, HealCircle, Sanctuary] (knownSpells Priest 4)
  , check "thunder hurts every foe and costs 3 SP" (True, Just 1)
      (let g = spellRound (replicate 5 Parry ++ [Cast Thunder Nothing]) (trained 5 4 4 start)
       in (maybe False (\b => all (all (< 99) . (.hp)) b.groups) (inBattle g), map (.sp) (memberAt 5 g.party)))
  , check "a spell for every foe hits as hard as one for one foe, for two or three times the SP" True
      (all (\(one, all') => diceOf one == diceOf all' && spellCost all' >= 2 * spellCost one && spellLevel all' > spellLevel one)
           [(FireBolt, Thunder), (FlameLance, Blizzard), (Inferno, Meteor)])
  , check "the flame lance strikes one foe for 4d6" True
      (all (\s => let g = spellRound (replicate 5 Parry ++ [Cast FlameLance (Just 0)]) ({ rng := fromSeed s } (trained 5 3 2 start))
                  in case filter isFoeHurt g.notes of
                       [FoeHurt _ d] => d >= 4 && d <= 24
                       _ => False) seeds)
  , check "a level 3 mage cannot call thunder yet" (replicate 5 Parry)
      (ordersOf (spellRound (replicate 5 Parry ++ [Cast Thunder Nothing]) (trained 5 3 4 start)))
  , check "a level 1 mage cannot call thunder" (replicate 5 Parry)
      (ordersOf (spellRound (replicate 5 Parry ++ [Cast Thunder Nothing]) start))
  , check "iron skin wards one member" [(0, 4)]
      (wardsOf (spellRound (replicate 5 Parry ++ [Cast IronSkin (Just 0)]) (trained 5 2 3 start)))
  , check "a stronger ward replaces a weaker one" (Just 4)
      (let b = MkBattle [MkGroup Skeleton [99, 99] []] [] 1 [(0, 2)] noBoons
           g = foldl (\acc, o => step (Give o) acc) (fighting b (trained 5 2 3 start)) (replicate 5 Parry ++ [Cast IronSkin (Just 0)])
       in map (\b' => wardOf b'.wards 0) (inBattle g))
  , check "a weaker ward does not lower a stronger one" (Just 4, Just 2)
      (let b = MkBattle [MkGroup Skeleton [99, 99] []] [] 1 [(0, 4)] noBoons
           g = foldl (\acc, o => step (Give o) acc) (fighting b (trained 2 2 3 start)) [Parry, Parry, Cast Prayer Nothing, Parry, Parry, Parry]
       in (map (\b' => wardOf b'.wards 0) (inBattle g), map (\b' => wardOf b'.wards 1) (inBattle g)))
  , check "wards turn monster blows aside" True
      (all (\s => let b = MkBattle [MkGroup Ogre [99] []] [] 1 [(0, 40), (1, 40), (2, 40)] noBoons
                      g = foldl (\acc, o => step (Give o) acc) (fighting b ({ rng := fromSeed s } start)) (replicate 6 Parry)
                  in not (any isFoeHit g.notes)) seeds)
  , check "thunder rolls for each foe" True
      (any (\s => let g = spellRound (replicate 5 Parry ++ [Cast Thunder Nothing]) ({ rng := fromSeed s } (trained 5 4 4 start))
                  in case filter isFoeHurt g.notes of
                       [a, b] => a /= b
                       _ => False) seeds)
  , check "wards last into the next round" (Just 4)
      (let g = spellRound (replicate 5 Parry ++ [Cast IronSkin (Just 0)]) (trained 5 2 3 start)
       in map (\_ => wardOf (wardsOf (foldl (\acc, o => step (Give o) acc) g (replicate 6 Parry))) 0) (inBattle g))
  , check "a heal outside battle spends SP and heals" (True, Just 1)
      (let g = step (CastOutside 2 Heal (Just 0)) ({ party $= updateAt 0 ({ hp := 1 }) } start)
       in (maybe False (\c => c.hp > 1) (memberAt 0 g.party), map (.sp) (memberAt 2 g.party)))
  , check "a heal on the dead fizzles but spends SP" ([Fizzled "ゴウ", SpellCast "ゴウ" Heal], Just 1)
      (let g = step (CastOutside 2 Heal (Just 0)) ({ party $= kill 0 } start)
       in (g.notes, map (.sp) (memberAt 2 g.party)))
  , check "a party heal costs two or three times the heal for one" True
      (all (\(one, all') => spellCost all' >= 2 * spellCost one && spellLevel all' >= spellLevel one)
           [(Heal, HealCircle), (DeepHeal, GreatHeal), (FullHeal, FullCircle)])
  , check "the heals come in steps of level" [1, 3, 4, 6, 6, 9]
      (map spellLevel [Heal, DeepHeal, HealCircle, FullHeal, GreatHeal, FullCircle])
  , check "the full heal restores and cures one member" (Just (20, False, False), Just 0)
      (let g0 = { party $= updateAt 0 ({ hp := 1, maxHp := 20, poisoned := True, paralyzed := True }) } (trained 2 6 4 start)
           g = step (CastOutside 2 FullHeal (Just 0)) g0
       in (map (\c => (c.hp, c.poisoned, c.paralyzed)) (memberAt 0 g.party), map (.sp) (memberAt 2 g.party)))
  , check "the perfect heal fills everyone" True
      (let g0 = { party $= map ({ hp := 1 }) } (trained 2 9 9 start)
           g = step (CastOutside 2 FullCircle Nothing) g0
       in all (\c => c.hp == c.maxHp) g.party)
  , check "the full heal works in battle too" True
      (let g = spellRound [Parry, Parry, Cast FullHeal (Just 0), Parry, Parry, Parry]
                 (trained 2 6 4 ({ party $= updateAt 0 ({ hp := 1, maxHp := 20 }) } start))
       in any (healedBy 19) g.notes)
  , check "no fire bolt outside battle" [CannotCast "ネロ" FireBolt]
      (step (CastOutside 5 FireBolt Nothing) start).notes
  , check "the healing ring reaches every living member and skips the dead" (True, Just 0)
      (let g0 = { party $= kill 0 . map ({ hp := 1 }) } (trained 2 4 5 start)
           g = step (CastOutside 2 HealCircle Nothing) g0
       in (all (\c => c.hp > 1) (drop 1 g.party), map (.hp) (memberAt 0 g.party)))
  , check "the cloak, which a quest asks for, is sold nowhere" False (any (\b => elem (Gear Cloak) (shopStock b)) allBurgs)
  , check "the new chests hold the cloak and the sword" (True, True)
      (( elem (Gear Cloak) (step Interact ({ party $= map ({ hp := 99, maxHp := 99 }) } (onFloor 1 (MkPos 9 5) North))).inventory
       , elem (Gear Sword) (step Interact (onFloor 2 (MkPos 9 9) North)).inventory ))
  , check "an opened chest is no longer drawn" (True, False)
      (let g = { party $= map ({ hp := 99, maxHp := 99 }) } (onFloor 1 (MkPos 9 5) North)
       in (featureAt (currentLevel g) (MkPos 9 5) == Chest, featureAt (currentLevel (step Interact g)) (MkPos 9 5) == Chest))
  ]


||| `n` rounds in which everyone parries, or as many as the battle lasts.
parryRounds : Nat -> Game -> Game
parryRounds Z g = g
parryRounds (S n) g = if isFighting g then parryRounds n (foldl (\acc, c => step c acc) g (replicate 6 (Give Parry))) else g

statusTests : List Result
statusTests =
  [ check "poison takes 1 HP a step" (MkPos 0 7, Just 11)
      (let g = step Forward (poison 0 start) in (g.pos, map (.hp) (memberAt 0 g.party)))
  , check "poison never takes the last HP" (Just 1)
      (map (.hp) (memberAt 0 (step Forward (poison 0 ({ party $= updateAt 0 ({ hp := 1 }) } start))).party))
  , check "poison takes 1 HP a round" (Just 11)
      (map (.hp) (memberAt 0 (parryRounds 1 (fighting (MkBattle [MkGroup Ogre [999] [0]] [] 1 [] noBoons) (poison 0 start))).party))
  , check "a paralysed member is not asked for orders" (Just 1)
      (chooser (paralyse 0 start).party (MkBattle [MkGroup Slime [5] []] [] 1 [] noBoons))
  , check "with no one able to act the party is lost" True
      (let gs = map (\s => parryRounds 30 (fighting (MkBattle [MkGroup Zombie [999] []] [] 1 [] noBoons)
                                             ({ rng := fromSeed s }
                                               (paralyse 0 ({ party $= \cs => foldl (flip kill) cs [1, 2, 3, 4] } start)))))
                    seeds
       in any isDefeated gs && all (\g => isDefeated g || not (null (actingIndices g.party))) gs)
  , check "a giant rat poisons in some seed" True
      (any (\s => any (.poisoned) (parryRounds 6 (fighting (MkBattle [MkGroup GiantRat [999] []] [] 1 [] noBoons)
                                                         ({ rng := fromSeed s } start))).party) seeds)
  , check "a zombie paralyses in some seed" True
      (any (\s => any (.paralyzed) (parryRounds 6 (fighting (MkBattle [MkGroup Zombie [999] []] [] 1 [] noBoons)
                                                          ({ rng := fromSeed s } start))).party) seeds)
  , check "a slime neither poisons nor paralyses" True
      (all (\s => not (any (\c => c.poisoned || c.paralyzed)
                           (parryRounds 6 (fighting (MkBattle [MkGroup Slime [999] []] [] 1 [] noBoons)
                                                    ({ rng := fromSeed s } start))).party)) seeds)
  , check "the poison needle poisons" True
      (let g = step Interact ({ party $= kill 3 } (at (MkPos 8 5) North))
       in elem (Poisoned "アルド") g.notes && maybe False (.poisoned) (memberAt 0 g.party))
  , check "a level 3 priest cures outside battle" (Just False, Just False)
      (let g = step (CastOutside 2 Cure (Just 0)) (trained 2 3 1 (paralyse 0 (poison 0 start)))
       in (map (.poisoned) (memberAt 0 g.party), map (.paralyzed) (memberAt 0 g.party)))
  , check "a paralysed priest cannot cast" [CannotCast "ゴウ" Cure]
      (step (CastOutside 2 Cure (Just 0)) (trained 2 3 1 (paralyse 2 (poison 0 start)))).notes
  , check "the cure works in battle" (Just False)
      (let g = spellRound [Parry, Parry, Cast Cure (Just 0), Parry, Parry, Parry] (trained 2 3 1 (poison 0 start))
       in map (.poisoned) (memberAt 0 g.party))
  , check "the suite cures poison, not paralysis" (Just (False, True))
      (map (\c => (c.poisoned, c.paralyzed)) (memberAt 0 (step (Lodge Suite) ({ gold := 1000 } (paralyse 0 (poison 0 inn)))).party))
  , check "the other rooms leave the poison" (Just True)
      (map (.poisoned) (memberAt 0 (step (Lodge Private) ({ gold := 1000 } (poison 0 inn))).party))
  , check "the temple cures both for 20 G" (Just (False, False), 80)
      (let g = step (Care 0) ({ gold := 100 } (paralyse 0 (poison 0 chapel)))
       in (map (\c => (c.poisoned, c.paralyzed)) (memberAt 0 g.party), g.gold))
  , check "the temple charges nothing for the healthy" ([NoTreatment "アルド"], 100)
      (let g = step (Care 0) ({ gold := 100 } chapel) in (g.notes, g.gold))
  , check "the temple is only at its door" [NotHere Chapel] (step (Care 0) ({ gold := 100 } inn)).notes
  , check "a poisoned and paralysed member round-trips the save" (Just (True, True))
      (loadText dun (saveText (paralyse 0 (poison 0 start))) >>= \g => map (\c => (c.poisoned, c.paralyzed)) (memberAt 0 g.party))
  , check "a version 2 save is read as unafflicted" True
      (let v2 = unlines (map (\l => if isPrefixOf "lambda-crawl save" l then "lambda-crawl save 2"
                                    else if isPrefixOf "member " l then joinBy "|" (take 9 (forget (split (== '|') l))) else l)
                            (lines (saveText start)))
       in map saveText (loadText dun v2) == Just (saveText ({ party $= map ({ sex := Male }) } start)))
  , check "the party panel marks poison" " 毒" (catalog Japanese).poisonMark
  , check "a paralysed caster cannot be chosen" (Nothing, CasterMenu) (pick (paralyse 2 start) CasterMenu 2)
  , check "a level 4 mage knows the return" [FireBolt, IronSkin, Sleep, FlameLance, Weaken, Thunder, Haste, Return] (knownSpells Mage 4)
  , check "the return takes the party from B3 to the town for 3 SP" (Just (fst dun.town, snd dun.town, Just 1))
      (let g = step (CastOutside 5 Return Nothing) (trained 5 4 4 (onFloor 2 (MkPos 9 9) North))
       in Just (g.floor, g.pos, map (.sp) (memberAt 5 g.party)))
  , check "returning with the fang wins" True
      (case (step (CastOutside 5 Return Nothing) ({ inventory := [DragonFang] } (trained 5 4 4 (onFloor 2 (MkPos 9 9) North)))).mode of
         Triumph => True
         _ => False)
  , check "a level 3 mage cannot return" [CannotCast "ネロ" Return]
      (step (CastOutside 5 Return Nothing) (trained 5 3 4 start)).notes
  , check "the return is not offered in battle" False
      (elem Return (spellsFor (fighting (MkBattle [MkGroup Slime [5] []] [] 1 [] noBoons) (trained 5 4 4 start)) 5))
  , check "the return cannot be ordered in battle" False
      (canOrder (trained 5 4 4 start).party 5 (Cast Return Nothing))
  ]

menuTests : List Result
menuTests =
  [ check "words wrap at the width" ["ab cd", "efg"] (wrapWords 5 ["ab", "cd", "efg"])
  , check "wide characters count two columns" ["あい", "う"] (wrapWords 4 ["あい", "う"])
  , check "six long Japanese orders fit on two rows" 2
      (length (wrapWords 80 (replicate 6 ("シオン:" ++ (catalog Japanese).orderName (Cast FullCircle Nothing)))))
  , check "stacks count each kind" [(Potion, 2), (IronKey, 1)] (stacks [Potion, IronKey, Potion])
  , check "the shop asks to buy or sell" ((Nothing, BuyMenu), (Nothing, SellMenu)) (pick start ShopMenu 0, pick start ShopMenu 1)
  , check "the shop buys by number" (Just (Core (Buy 2)), BuyMenu) (pick start BuyMenu 2)
  , check "and sells by number" (Just (Core (Sell 1)), SellMenu) (pick start SellMenu 1)
  , check "back from buying is the shop" ShopMenu (back start BuyMenu)
  , check "the inn has five rooms" ((Just (Core (Lodge Stables)), NoMenu), (Just (Core (Lodge Suite)), NoMenu), (Nothing, InnMenu))
      (pick start InnMenu 0, pick start InnMenu 4, pick start InnMenu 5)
  , check "the temple cares for the member chosen" (Just (Core (Care 3)), TempleMenu) (pick start TempleMenu 3)
  , check "the camp leads to items, spells, members, order, quests, sleep and away"
      [(Nothing, ItemMenu), (Nothing, CasterMenu), (Nothing, DetailPick), (Nothing, OrderMenu False Nothing), (Nothing, QuestLog), (Nothing, BookMenu), (Just (Core Bivouac), CampMenu), (Nothing, BishopMenu), (Nothing, NoMenu)]
      (map (pick start CampMenu) [0, 1, 2, 3, 4, 5, 6, 7, 8])
  , check "the book opens the kinds met, not the others" [BookPage 2, BookMenu, BookMenu]
      (map (\n => snd (pick ({ bestiary := [(Bat, 1, 0)] } start) BookMenu n)) [2, 0, 30])
  , check "back from a page is the book, and from the book the camp" [BookMenu, CampMenu]
      (map (back start) [BookPage 2, BookMenu])
  , check "the next kills that teach more" [1, 5, 5, 10, 0] (map loreNext [0, 1, 4, 9, 12])
  , check "a long name is cut with an ellipsis, a wide character kept whole"
      ["アルド", "アレクサン…", "アレクサ…", "abcde…"]
      [fitName 6 "アルド", fitName 11 "アレクサンドラ", fitName 10 "アレクサンドラ", fitName 6 "abcdefgh"]
  , check "the names get what the widest row leaves, from 6 to 16 columns" [10, 6, 16]
      [nameColumns 30 [12, 20, 18], nameColumns 30 [26], nameColumns 30 [8]]
  , check "two members change places" [1, 0, 2] (swapAt 0 1 [0, 1, 2])
  , check "a place out of the line moves nobody" [0, 1, 2] (swapAt 0 5 [0, 1, 2])
  , check "the order menu picks one member, then the place to swap with"
      [(Nothing, OrderMenu False (Just 1)), (Just (Core (Swap 1 4)), OrderMenu False Nothing), (Nothing, OrderMenu False Nothing), (Nothing, OrderMenu True Nothing)]
      [pick start (OrderMenu False Nothing) 1, pick start (OrderMenu False (Just 1)) 4, pick start (OrderMenu False (Just 1)) 1, pick start (OrderMenu True Nothing) 9]
  , check "back from the order goes where it came from" [OrderMenu True Nothing, TavernMenu, CampMenu]
      (map (back start) [OrderMenu True (Just 2), OrderMenu True Nothing, OrderMenu False Nothing])
  , check "a swap brings a back-row member to the front" (map (\i => maybe "" (.name) (getAt i start.party)) [3, 1, 2, 0, 4, 5])
      (map (.name) (step (Swap 0 3) start).party)
  , check "back from the camp's lists is the camp" [CampMenu, CampMenu, CampMenu]
      (map (back start) [ItemMenu, CasterMenu, DetailPick])
  , check "gear in the items is not used from there" (Nothing, ItemMenu) (pick ({ inventory := [Gear Sword] } start) ItemMenu 0)
  , check "a member's screen opens each of the four slots while camping"
      [(Nothing, GearPick 1 Hand), (Nothing, GearPick 1 Body), (Nothing, GearPick 1 Arm), (Nothing, GearPick 1 Head), (Nothing, Detail 1)]
      (map (pick start (Detail 1)) [0, 1, 2, 3, 4])
  , check "a slot's first choice takes off what is there" (Just (Core (Unequip 1 Arm)), Detail 1)
      (pick start (GearPick 1 Arm) 0)
  , check "the gear to change to, by kind" (Just (Core (Equip Mace 2)), Detail 2)
      (pick ({ inventory := [Gear Leather, Gear Sword, Gear Mace, Gear Sword] } start) (GearPick 2 Hand) 2)
  , check "each slot is offered its own gear" ([Gear Sword, Gear Mace], [Gear Leather], [Gear SmallShield], [Gear IronHelm])
      (let g = { inventory := [Gear Leather, Gear Sword, Gear IronHelm, Gear Mace, Gear SmallShield, Gear Sword] } start
       in (gearChoices g Hand, gearChoices g Body, gearChoices g Arm, gearChoices g Head))
  , check "a shield and a helm add to the armour class" (Just 3)
      (let g0 = { inventory := [Gear SmallShield, Gear IronHelm] } start
           base = maybe 0 armourClass (memberAt 0 g0.party)
           g = step (Equip IronHelm 0) (step (Equip SmallShield 0) g0)
       in map (\c => armourClass c - base) (memberAt 0 g.party))
  , check "the shield and helm come off into the inventory" (Just (Nothing, Nothing), [Gear SmallShield, Gear IronHelm])
      (let g0 = step (Equip IronHelm 0) (step (Equip SmallShield 0) ({ inventory := [Gear SmallShield, Gear IronHelm] } start))
           g = step (Unequip 0 Head) (step (Unequip 0 Arm) g0)
       in (map (\c => (c.shield, c.helm)) (memberAt 0 g.party), g.inventory))
  , check "a mage cannot take up a shield" [CannotEquip "ネロ" SmallShield]
      (take 1 (step (Equip SmallShield 5) ({ inventory := [Gear SmallShield] } start)).notes)
  , check "the mage staff adds 2 to the most SP, and taking it off loses them" (Just (4, 4), Just 2)
      (let g = step (Equip MageStaff 5) ({ inventory := [Gear MageStaff] } start)
           g' = step (Unequip 5 Hand) ({ party $= updateAt 5 ({ sp := 4 }) } g)
       in (map (\c => (maxSp c, c.sp)) (memberAt 5 ({ party $= updateAt 5 ({ sp := 4 }) } g).party), map (.sp) (memberAt 5 g'.party)))
  , check "the thief's dagger is for thieves" [False, True, False, False]
      (map (\c => canUse c ThiefDagger) [Fighter, Thief, Priest, Mage])
  , check "the shield and helm are saved" (Just (Just LargeShield, Just MithrilHelm))
      (map (\g => map (\c => (c.shield, c.helm)) (memberAt 0 g.party))
           (loadText dun (saveText ({ party $= updateAt 0 ({ shield := Just LargeShield, helm := Just MithrilHelm }) } start))) >>= id)
  , check "every shop sells a shield, a cap and a staff" True
      (all (\b => all (\k => elem (Gear k) (shopStock b)) [SmallShield, LeatherCap, OakStaff]) allBurgs)
  , check "the mirror shield and the mithril helm are found, not sold" True
      (not (any (\b => any (\k => elem (Gear k) (shopStock b)) [MirrorShield, MithrilHelm]) allBurgs))
  , check "in battle the member's screen only shows" (Nothing, Detail 1)
      (pick (fighting (MkBattle [MkGroup Slime [5] []] [] 1 [] noBoons) start) (Detail 1) 0)
  , check "casting outside battle goes back to the camp" CampMenu
      (snd (pick (trained 2 3 1 start) (SpellTarget 2 Heal) 0))
  , check "an antidote asks whom" (Nothing, ItemTarget Antidote) (pick ({ inventory := [Antidote] } start) ItemMenu 0)
  , check "a potion asks whom" (Nothing, ItemTarget Potion) (pick ({ inventory := [Potion] } start) ItemMenu 0)
  , check "then the member gets it" (Just (Core (PotionOn 3)), ItemMenu) (pick start (ItemTarget Potion) 3)
  , check "the key is not usable from the menu" (Nothing, ItemMenu) (pick ({ inventory := [IronKey] } start) ItemMenu 0)
  , check "a mage has nothing to cast while exploring" (Nothing, CasterMenu) (pick start CasterMenu 5)
  , check "a priest opens the spell list" (Nothing, SpellMenu 2) (pick start CasterMenu 2)
  , check "a heal asks for a target" (Nothing, SpellTarget 2 Heal) (pick start (SpellMenu 2) 0)
  , check "the target completes the cast" (Just (Core (CastOutside 2 Heal (Just 0))), CampMenu) (pick start (SpellTarget 2 Heal) 0)
  , check "in battle a fire bolt becomes an order" (Just (Core (Give (Cast FireBolt Nothing))), NoMenu)
      (pick (fighting (MkBattle [MkGroup Slime [5] []] [] 1 [] noBoons) start) (SpellMenu 5) 0)
  , check "a spell without the SP stays in the list" (Nothing, SpellMenu 5)
      (pick (fighting (MkBattle [MkGroup Slime [5] []] [] 1 [] noBoons) (trained 5 1 0 start)) (SpellMenu 5) 0)
  , check "a dead caster cannot be chosen" (Nothing, CasterMenu) (pick ({ party $= kill 2 } start) CasterMenu 2)
  , check "a dead target cannot be chosen" (Nothing, SpellTarget 2 Heal) (pick ({ party $= kill 0 } start) (SpellTarget 2 Heal) 0)
  , check "a number past the party cannot be chosen" (Nothing, SpellTarget 2 Heal) (pick start (SpellTarget 2 Heal) 6)
  , check "backspace from a target goes back to the spells" (SpellMenu 2) (back start (SpellTarget 2 Heal))
  , check "backspace from the spells in battle closes" NoMenu
      (back (fighting (MkBattle [MkGroup Slime [5] []] [] 1 [] noBoons) start) (SpellMenu 5))
  ]

configTests : List Result
configTests =
  [ check "no arguments" (Right (MkOptions Nothing Nothing Nothing False)) (parseArgs [])
  , check "a seed also starts a new game" (Right (MkOptions (Just 7) Nothing Nothing True)) (parseArgs ["--seed", "7"])
  , check "language and new" (Right (MkOptions Nothing (Just Japanese) Nothing True)) (parseArgs ["--lang", "ja", "--new"])
  , check "a bad seed" (Left (BadSeed "x")) (parseArgs ["--seed", "x"])
  , check "a bad language" (Left (BadLang "fr")) (parseArgs ["--lang", "fr"])
  , check "a seed without a value" (Left (BadSeed "")) (parseArgs ["--seed"])
  , check "a language without a value" (Left (BadLang "")) (parseArgs ["--lang"])
  , check "a seed past 64 bits" (Left (BadSeed "18446744073709551616")) (parseArgs ["--seed", "18446744073709551616"])
  , check "an unknown argument" (Left (UnknownArg "-v")) (parseArgs ["-v"])
  , check "English by default" English defaults.lang
  , check "the config sets the language" Japanese (parseConfig "# comment\n lang =  ja \n" defaults).lang
  , check "broken lines and unknown keys are ignored" English (parseConfig "lang\nfoo = 1\nlang = xx\n" defaults).lang
  , check "the config round-trips" Japanese (parseConfig (renderConfig (setLang Japanese defaults)) defaults).lang
  , check "the options menu toggles the language" (Just ToggleLang, OptionsMenu) (pick start OptionsMenu 0)
  , check "the second option toggles the colours" (Just ToggleColor, OptionsMenu) (pick start OptionsMenu 1)
  , check "--color 256" (Right (MkOptions Nothing Nothing (Just Ansi256) False)) (parseArgs ["--color", "256"])
  , check "a bad colour" (Left (BadColor "16")) (parseArgs ["--color", "16"])
  , check "the config sets the colours" (Just TrueColor) (parseConfig "color = truecolor\n" defaults).color
  , check "colours are automatic by default" Nothing defaults.color
  , check "the colours round-trip" (Just Ansi256)
      (parseConfig (renderConfig (setColor (Just Ansi256) defaults)) defaults).color
  , check "black, white and red in 256 colours" [16, 231, 196] [to256 0 0 0, to256 255 255 255, to256 255 0 0]
  , check "a mid grey goes to the grey ramp" 244 (to256 128 128 128)
  , check "a cube colour stays in the cube" 67 (to256 95 135 175)
  , check "TrueColor keeps RGB" (RGB 1 2 3) (adapt TrueColor (RGB 1 2 3))
  , check "a view pixel keeps RGB in TrueColor too" (RGB 1 2 3) (adaptAt TrueColor 3 5 (RGB 1 2 3))
  , check "the frame is lit on the top and left, shaded on the bottom and right, and only on the edge"
      (True, True, True, False)
      (frameAt 0 10 == frameAt 10 0, frameAt 47 10 == frameAt 10 39, frameAt 0 10 /= frameAt 47 10, isJust (frameAt 1 1))
  , check "a grey and a dark colour are not dithered in 256 colours" (1, 1)
      (length (nub (tile (128, 128, 128))), length (nub (tile (44, 36, 28))))
  , check "a faint blue grey stays blue, a faint brown stays brown" (True, True)
      (let (r, _, b) = mean (tile (112, 124, 148)) in b > r + 4,
       let (r, g, b) = mean (tile (176, 140, 100)) in r > g && g > b)
  , check "the dither only mixes a grey and one hue" True
      (all (\c => length (filter (< 232) (nub (tile c))) <= 1) [(112, 124, 148), (176, 140, 100), (120, 96, 72), (150, 150, 120)])
  , check "each catalogue names six members" (6, 6) (length en.partyNames, length ja.partyNames)
  , check "each catalogue speaks its language" ("You bump into a wall.", "壁にぶつかった。") (en.noteText Bumped, ja.noteText Bumped)
  , check "a Japanese blow says it is damage"
      ("ベルカがスライムに 3 のダメージ", "スライムがベルカに 1 のダメージ", "スライムに 5 のダメージ")
      (ja.noteText (Hit "ベルカ" Slime 3), ja.noteText (FoeHit Slime "ベルカ" 1), ja.noteText (FoeHurt Slime 5))
  , check "a short log line is not wrapped" ["Slime hits Belka for 1"]
      (wrapCells 31 "Slime hits Belka for 1")
  , check "an English log line wraps at a space" ["Aldo hits Giant Rat for 12 and", " more"]
      (wrapCells 31 "Aldo hits Giant Rat for 12 and more")
  , check "a long Japanese log line wraps to the panel and keeps every character"
      (True, "アルフォンシーヌがスライムに12のダメージ")
      (let ls = wrapCells 31 (ja.noteText (Hit "アルフォンシーヌ" Slime 12))
       in (length ls == 2 && all (\l => cast (stringWidth l) <= the Int 31) ls,
           pack (filter (/= ' ') (unpack (concat ls)))))
  , check "a wrapped line does not start with a closing mark"
      True
      (all (\l => not (isPrefixOf " 、" l || isPrefixOf " 。" l || isPrefixOf " っ" l))
           (wrapCells 10 "あいうえおかきくけ、こさしすせそ。たちつてと"))
  , check "every wrapped line fits" True
      (all (\l => cast (stringWidth l) <= the Int 12)
           (wrapCells 12 "時の亡者がアルフォンシーヌとシャルロッテに 120 のダメージ"))
  ]

||| A game with something of every kind a save keeps.
rich : Game
rich =
  { floors $= updateAt 1 (unlock (MkPos 0 7) South) . updateAt 0 (clearCell (MkPos 3 2))
  , known := [(0, MkPos 7 7), (2, MkPos 4 6)]
  , visited := [(0, MkPos 0 8), (1, MkPos 9 0), (1, MkPos 2 3)]
  , inventory := [Potion, Gear Sword, Potion, IronKey]
  , party $= updateAt 0 ({ wielded := Just Mace, worn := Just Leather, xp := 30, level := 2, hp := 5 })
             . updateAt 2 ({ sp := 1 }) . kill 3
  , gold := 77, rng := fromSeed 99, encounterRate := 7, steps := 42
  , facing := East, floor := 1, pos := MkPos 2 3 } start

||| The save of `rich` with the lines changed by `f`.
edited : (List String -> List String) -> String
edited f = unlines (f (lines (saveText rich)))

roundNotesOf : (List Character, Battle, Rng, List Note, Outcome) -> List Note
roundNotesOf (_, _, _, ns, _) = ns

||| A round in which every member parries: only the monsters act.
foesOnly : List Group -> Bits64 -> (List Character, Battle, Rng, List Note, Outcome)
foesOnly gs s = fightRound start.party (MkBattle gs (replicate 6 Parry) 1 [] noBoons) (fromSeed s)

||| The map of a dungeon's floor (from 0), if it has one.
floorOf : Site -> Nat -> Maybe Nat
floorOf s n = lookup (Depth s n) (zip dun.places [0 .. length dun.places])

isSpring : Nat -> Bool
isSpring f = maybe False (\p => p == Depth Spring 0 || p == Depth Spring 1) (getAt f dun.places)

||| A step onto the guardian's cell, from the open cell beside it.
guardianStep : MonsterKind -> Game -> Game
guardianStep k g =
  case find (\(_, _, _, k') => k' == k) guardianPosts of
    Nothing => g
    Just (s, n, p, _) =>
      let f = fromMaybe 0 (floorOf s n)
          (beside, d) = fromMaybe (p, North) (find (\(q, d) => passable f q d) (around p))
      in step Forward ({ floor := f, pos := beside, facing := d, mode := Exploring, notes := [] } g)
  where
    around : Pos -> List (Pos, Dir)
    around p = [(MkPos p.x (p.y + 1), North), (MkPos p.x (p.y - 1), South), (MkPos (p.x - 1) p.y, East), (MkPos (p.x + 1) p.y, West)]
    passable : Nat -> Pos -> Dir -> Bool
    passable f q d = let g' = step Forward ({ floor := f, pos := q, facing := d, mode := Exploring, notes := [] } g)
                 in g'.pos /= q

||| The same with a party nobody can fell in one round.
toughFoesOnly : List Group -> Bits64 -> (List Character, Battle, Rng, List Note, Outcome)
toughFoesOnly gs s = fightRound (map ({ hp := 999, maxHp := 999 }) start.party) (MkBattle gs (replicate 6 Parry) 1 [] noBoons) (fromSeed s)

||| A note that starts a monster's action: a breath, a blow or a miss.
dragonActs : Note -> Bool
dragonActs (Breath Dragon) = True
dragonActs (FoeHit Dragon _ _) = True
dragonActs (FoeMiss Dragon _) = True
dragonActs _ = False

isFallen : Note -> Bool
isFallen (Fallen _) = True
isFallen _ = False

roundNotes : (List Character, Battle, Rng, List Note, Outcome) -> List Note
roundNotes (_, _, _, ns, _) = ns

roundGroups : (List Character, Battle, Rng, List Note, Outcome) -> List Group
roundGroups (_, b, _, _, _) = b.groups

hitBy : String -> Note -> Maybe Int
hitBy a (Hit b _ d) = if a == b then Just d else Nothing
hitBy _ _ = Nothing

hurtKind : Note -> Maybe MonsterKind
hurtKind (FoeHurt k _) = Just k
hurtKind _ = Nothing

||| Standing next to the dragon's lair on B5, facing it.
byTheLair : Game
byTheLair = onFloor labyrinthB5 (MkPos 6 4) East

||| Give these orders one by one.
orders : List Order -> Game -> Game
orders os g = foldl (\acc, o => step (Give o) acc) g os

deepTests : List Result
deepTests =
  [ check "B3 leads down to B4, and B4 to B5" (Just (labyrinthB4, MkPos 4 0), Just (labyrinthB5, MkPos 1 7))
      (linkFrom dun 2 (MkPos 4 0), linkFrom dun labyrinthB4 (MkPos 1 7))
  , check "the way down on B4 is only through the seal" (False, True)
      (let lv = floorAt labyrinthB4
           down = MkPos 1 7
       in (elem down (reachableBy (\e => e /= Wall && e /= Sealed) lv (MkPos 4 0)), elem down (reachable lv (MkPos 4 0))))
  , check "the seal holds without the orb" (MkPos 2 7, [SealedDoor])
      (let g = step Forward (onFloor labyrinthB4 (MkPos 2 7) West) in (g.pos, take 1 g.notes))
  , check "the orb breaks the seal for good" (MkPos 1 7, True, Door)
      (let g = step Forward ({ inventory := [Orb] } (onFloor labyrinthB4 (MkPos 2 7) West))
       in (g.pos, elem Unsealed g.notes, edgeAt (currentLevel g) (MkPos 2 7) West))
  , check "one lair, on B5" [MkPos 7 4] (findAll Lair (floorAt labyrinthB5))
  , check "the dragon roams nowhere" False (any (elem Dragon) dun.monsters)
  , check "the lair wakes the dragon" ("Fighting", [Dragon], True)
      (let g = step Forward byTheLair
       in (isMode g, maybe [] (map (.kind) . (.groups)) (inBattle g), elem DragonRoars g.notes))
  , check "there is no running from the dragon" ("Fighting", [NoFleeing])
      (let g = step Run (step Forward byTheLair) in (isMode g, take 1 g.notes))
  , check "the fallen dragon leaves its fang and an empty lair" True
      (any (\s => let g0 = step Forward ({ rng := fromSeed s } byTheLair)
                      g1 = { mode := Fighting (MkBattle [MkGroup Dragon [1] []] [] 1 [] noBoons) } g0
                      g = orders [Fight 0, Fight 0, Fight 0, Parry, Parry, Parry] g1
                  in isMode g == "Exploring" && has DragonFang g && elem DragonSlain g.notes
                     && featureAt (currentLevel g) (MkPos 7 4) == Plain) seeds)
  , check "a won battle elsewhere takes no fang" False
      (any (\s => let g = orders [Fight 0, Fight 0, Fight 0, Parry, Parry, Parry]
                            ({ rng := fromSeed s, mode := Fighting (MkBattle [MkGroup Dragon [1] []] [] 1 [] noBoons) } start)
                  in has DragonFang g) seeds)
  , check "wraiths and the dragon never sleep; wraiths are undead" (False, False, True, False)
      (sleepy Wraith, sleepy Dragon, undead Wraith, undead Troll)
  , check "a salamander breathes fire some rounds" True
      (any (\s => elem (Breath Salamander) (roundNotes (foesOnly [MkGroup Salamander [30] []] s))) seeds)
  , check "the fire burns only the front row" True
      (all (\s => all (\n => case n of
                               Burned a _ => elem a (take 3 names)
                               _ => True) (roundNotes (toughFoesOnly [MkGroup Dragon [90] []] s))) seeds)
  , check "the dragon acts twice a round" True
      (all (\s => length (filter dragonActs (roundNotes (toughFoesOnly [MkGroup Dragon [90] []] s))) == 2) seeds)
  , check "the dragon's second turn waits for someone standing" True
      (all (\s => let ns = roundNotes (fightRound (map ({ hp := 1 }) (take 1 start.party)) (MkBattle [MkGroup Dragon [90] []] [Parry] 1 [] noBoons) (fromSeed s))
                  in not (any dragonActs (drop 1 (dropWhile (not . isFallen) ns)))) seeds)
  , check "a dark mage casts at the back row too" True
      (any (\s => any (\n => case n of
                               FoeBolt _ a _ => elem a (drop 3 names)
                               _ => False) (roundNotes (foesOnly [MkGroup DarkMage [20, 20] []] s))) seeds)
  , check "trolls regrow, the dead do not" True
      (all (\s => map (.hp) (roundGroups (foesOnly [MkGroup Troll [0, 10] []] s)) == [[0, 13]]) seeds)
  , check "a mummy's touch may paralyse" True
      (any (\s => any (\n => case n of
                               Paralyzed _ => True
                               _ => False) (roundNotes (foesOnly [MkGroup Mummy [20, 20, 20] []] s))) seeds)
  , check "the holy mace strikes the undead harder" True
      (let p = updateAt 0 ({ wielded := Just HolyMace }) start.party
           hits = concatMap (\s => let (_, _, _, ns, _) = fightRound p (MkBattle [MkGroup Skeleton [99] []] [Fight 0, Parry, Parry, Parry, Parry, Parry] 1 [] noBoons) (fromSeed s)
                                   in mapMaybe (hitBy "アルド") ns) seeds
       in not (null hits) && all (>= 9) hits)
  , check "the deep spells" [(Mage, 6, 6, False, True), (Priest, 5, 4, True, False), (Priest, 6, 3, False, True)]
      (map (\s => (spellClass s, spellLevel s, spellCost s, outsideBattle s, battleSpell s)) [Blizzard, Raise, HolyLight])
  , check "a level 6 priest knows them" True
      (all (\s => elem s (knownSpells Priest 6)) [Raise, HolyLight])
  , check "the holy light touches only the undead" True
      (all (\s => let p = updateAt 2 ({ level := 6, sp := 7 }) start.party
                      (_, _, _, ns, _) = fightRound p (MkBattle [MkGroup Skeleton [99] [], MkGroup Slime [99] []]
                                                    [Parry, Parry, Cast HolyLight Nothing, Parry, Parry, Parry] 1 [] noBoons) (fromSeed s)
                  in elem (SpellCast "ゴウ" HolyLight) ns && all (\n => case n of
                                                                     FoeHurt k _ => k == Skeleton
                                                                     _ => True) ns) seeds)
  , check "the blizzard reaches every group" True
      (all (\s => let p = updateAt 5 ({ level := 6, sp := 6 }) start.party
                      (_, _, _, ns, _) = fightRound p (MkBattle [MkGroup Ogre [99] [], MkGroup Slime [99] []]
                                                    [Parry, Parry, Parry, Parry, Parry, Cast Blizzard Nothing] 1 [] noBoons) (fromSeed s)
                  in all (\k => elem k (mapMaybe hurtKind ns)) [Ogre, Slime]) seeds)
  , check "the raising brings back the dead with 1 HP" (Just (1, False), [Raised "アルド"])
      (let g = step (CastOutside 2 Raise (Just 0)) (trained 2 5 6 (poison 0 ({ party $= kill 0 } start)))
       in (map (\c => (c.hp, c.poisoned)) (memberAt 0 g.party), take 1 g.notes))
  , check "the raising is only for the dead" (Nothing, SpellTarget 2 Raise)
      (pick (trained 2 5 6 start) (SpellTarget 2 Raise) 0)
  , check "and picks the dead" (Just (Core (CastOutside 2 Raise (Just 0))), CampMenu)
      (pick (trained 2 5 6 ({ party $= kill 0 } start)) (SpellTarget 2 Raise) 0)
  , check "the deep gear" [(True, 3, 5, 0), (True, 2, 3, 0), (False, 0, 0, 6)]
      (map (\k => (isWeapon k, hitBonus k, damageBonus k, acBonus k)) [FlameSword, HolyMace, Mithril])
  , check "who may use it" [True, False, True, False, True, False]
      [ canUse Thief FlameSword, canUse Priest FlameSword, canUse Priest HolyMace, canUse Thief HolyMace
      , canUse Thief Mithril, canUse Mage Mithril ]
  , check "the deep gear and the fang are saved" (Just [Gear FlameSword, Gear HolyMace, Gear Mithril, DragonFang])
      (map (.inventory) (loadText dun (saveText ({ inventory := [Gear FlameSword, Gear HolyMace, Gear Mithril, DragonFang] } start))))
  , check "a save from before the deep floors gets them fresh" (Just (44, True))
      (map (\g => (length g.floors, map (.grid) (getAt labyrinthB5 g.floors) == Just (floorAt labyrinthB5).grid))
           (loadText dun (unlines (takeWhile (/= "map 7") (lines (saveText start))))))
  , check "an older save's B3 gets the new stair down" DownStairs
      (maybe Plain (\g => maybe Plain (\lv => featureAt lv (MkPos 4 0)) (getAt 2 g.floors))
         (loadText dun (unlines (map (\l => if l == "row |$ . . .|> . . . .D$|" then "row |$ . . .|. . . . .D$|" else l)
                                    (lines (saveText start))))))
  , check "the fang shows in the status" " 竜の牙" ((catalog Japanese).inventoryText [DragonFang])
  , check "levels past 5 take longer" [900, 1400, 2000, 2700] (map nextLevelAt [5, 6, 7, 8])
  , check "the dragon's names" ("魔竜", "Dragon Fang") ((catalog Japanese).monsterName Dragon, (catalog English).itemName DragonFang)
  ]

||| A game at the tavern with this many bonus points.
withBonus : Nat -> Game
withBonus n = { bonus := n } tavern

raceTests : List Result
raceTests =
  [ check "what an ability is worth" [-2, -1, 0, 0, 1, 2, 3] (map modifier [5, 7, 8, 13, 14, 16, 18])
  , check "the standard abilities are worth nothing" True
      (all (\c => all (\v => modifier v == 0) (abilityList (standard c)) && qualifies c (standard c)) allClasses)
  , check "the starting party is human and standard" True
      (all (\c => c.race == Human && c.abilities == standard c.cls) start.party)
  , check "strength adds to hitting and to the blow" (attackBonus (recruit "a" Fighter) + 2, (damageDice (recruit "a" Fighter)).bonus + 2)
      (let c = { abilities.str := 16 } (recruit "a" Fighter) in (attackBonus c, (damageDice c).bonus))
  , check "agility adds to the armour" (armourClass (recruit "a" Thief) + 1)
      (armourClass ({ abilities.agi := 15 } (recruit "a" Thief)))
  , check "wits add SP, never below 1" (4, 1, 4)
      (maxSp ({ abilities.iq := 16 } (recruit "a" Mage)), maxSp ({ abilities.iq := 3 } (recruit "a" Mage)),
       maxSp ({ abilities.piety := 16 } (recruit "a" Priest)))
  , check "vitality adds to the first HP" (13, 3)
      ((recruitAs "a" Dwarf (MkAbilities 11 7 10 16 5 6) Fighter).hp, (recruitAs "a" Hobbit (MkAbilities 5 13 7 3 10 15) Mage).hp)
  , check "and to each level's HP" True
      (all (\s => let c = { abilities.vit := 18 } (plainCharacter "a" Fighter 1 10 10 0 0)
                      (c', _, _) = gainXp 60 c (fromSeed s)
                  in c'.maxHp >= 14) seeds)
  , check "the classes ask for an ability" [True, False, False, False, False, False, False, False]
      (map (\c => qualifies c (MkAbilities 11 10 10 10 10 10)) allClasses)
  , check "the bonus is 6 to 10, or 10 more" True
      (all (\s => let b = (step RollBonus ({ rng := fromSeed s } tavern)).bonus in (b >= 6 && b <= 10) || (b >= 16 && b <= 20)) seeds)
  , check "the bonus sometimes comes big" True
      (any (\s => (step RollBonus ({ rng := fromSeed s } tavern)).bonus >= 16) [1 .. 200])
  , check "a point goes to the ability chosen" (Nothing, StatsMenu Elf ({ agi := 10 } (raceBase Elf)))
      (pick (withBonus 3) (StatsMenu Elf (raceBase Elf)) 4)
  , check "no point past the bonus" (Nothing, StatsMenu Elf ({ str := 8 } (raceBase Elf)))
      (pick (withBonus 1) (StatsMenu Elf ({ str := 8 } (raceBase Elf))) 0)
  , check "no ability past 18" (MkAbilities 18 8 8 8 8 9) (raise 0 (MkAbilities 18 8 8 8 8 9))
  , check "undo, roll again, and done only with every point spent"
      [ (Nothing, StatsMenu Human (raceBase Human)), (Just (Core RollBonus), StatsMenu Human (raceBase Human))
      , (Nothing, StatsMenu Human ({ str := 9 } (raceBase Human))) ]
      (map (pick (withBonus 3) (StatsMenu Human ({ str := 9 } (raceBase Human)))) [6, 7, 8])
  , check "with every point spent, the classes" (Nothing, ClassMenu Human ({ str := 11 } (raceBase Human)))
      (pick (withBonus 3) (StatsMenu Human ({ str := 11 } (raceBase Human))) 8)
  , check "only a class the abilities allow" ((Nothing, SexMenu Human ({ str := 11 } (raceBase Human)) Fighter), (Nothing, ClassMenu Human ({ str := 11 } (raceBase Human))))
      (pick start (ClassMenu Human ({ str := 11 } (raceBase Human))) 0, pick start (ClassMenu Human ({ str := 11 } (raceBase Human))) 3)
  , check "back goes a step at a time" [TavernMenu, RaceMenu, StatsMenu Elf (raceBase Elf), ClassMenu Elf (raceBase Elf), SexMenu Elf (raceBase Elf) Mage]
      [back start RaceMenu, back start (StatsMenu Elf (raceBase Elf)), back start (ClassMenu Elf (raceBase Elf)), back start (SexMenu Elf (raceBase Elf) Mage), back start (NameEntry Elf (raceBase Elf) Mage Female "a")]
  , check "the tavern makes the member of that race" (Just (Elf, MkAbilities 7 14 10 6 9 6, 3))
      (map (\c => (c.race, c.abilities, c.sp)) (head' (step (Recruit Male "リナ" Elf (MkAbilities 7 14 10 6 9 6) Mage) tavern).roster))
  , check "but not a class the abilities forbid" [NotQualified Mage]
      (take 1 (step (Recruit Male "リナ" Elf (raceBase Elf) Mage) tavern).notes)
  , check "nor more points than were rolled" [NotQualified Fighter]
      (take 1 (step (Recruit Male "リナ" Human (MkAbilities 18 18 18 18 18 18) Fighter) tavern).notes)
  , check "the points are gone once spent" 0 (step (Recruit Male "リナ" Elf (MkAbilities 7 14 10 6 9 6) Mage) tavern).bonus
  , check "a save with an ability past 18 is refused" Nothing
      (map (const ()) (loadText dun (unlines (map (\l => if isPrefixOf "member アルド" l then "member アルド|fighter|1|12|12|0|0|-|-|-|-|human|19,8,8,12,10,9" else l)
                                                (lines (saveText start))))))
  , check "nor abilities the race could not have" [NotQualified Fighter]
      (take 1 (step (Recruit Male "リナ" Hobbit (MkAbilities 11 7 7 6 10 19) Fighter) tavern).notes)
  , check "races and abilities are saved" (Just [(Elf, MkAbilities 7 14 10 6 9 6)])
      (map (map (\c => (c.race, c.abilities)) . (.roster)) (loadText dun (saveText (step (Recruit Male "リナ" Elf (MkAbilities 7 14 10 6 9 6) Mage) tavern))))
  , check "a member of an older save is a standard human" (Just [(Human, standard Priest)])
      (map (map (\c => (c.race, c.abilities)) . (.roster))
           (loadText dun (unlines (map (\l => if isPrefixOf "reserve " l then "reserve リナ|priest|1|8|8|2|0|-|-|-|-" else l)
                                      ("lambda-crawl save 5" :: drop 1 (lines (saveText (step (Recruit Male "リナ" Human (standard Priest) Priest) tavern))))))))
  , check "luck turns poison aside some of the time" True
      (any (\s => any (\n => case n of
                               Resisted _ => True
                               _ => False)
                      (let p = map ({ abilities.luck := 18 }) start.party
                       in roundNotesOf (fightRound p (MkBattle [MkGroup GiantRat [20, 20, 20, 20, 20] []] (replicate 6 Parry) 1 [] noBoons) (fromSeed s)))) seeds)
  , check "a lucky member may dodge a trap" True
      (any (\s => any (\n => case n of
                               Dodged _ => True
                               _ => False)
                      (step Forward ({ rng := fromSeed s, party $= map ({ abilities.luck := 18 }) . noThief } (at (MkPos 6 7) East))).notes) seeds)
  , check "the names of the races" ("ドワーフ", "Hobbit") ((catalog Japanese).label (RaceName Dwarf), (catalog English).label (RaceName Hobbit))
  ]

||| In the town at (x, y), facing this way.
inTown : Int -> Int -> Dir -> Game
inTown x y d = { floor := townMap, pos := MkPos x y, facing := d, visited := [(townMap, MkPos x y)] } start

||| Fighting one group of this kind, every monster at 1 HP, with a quest taken.
huntOf : MonsterKind -> Nat -> Quest -> Nat -> Bits64 -> Game
huntOf k n q m s =
  orders [Fight 0, Fight 0, Fight 0, Parry, Parry, Parry]
    ({ rng := fromSeed s, quests := [(q, m)], mode := Fighting (MkBattle [MkGroup k (replicate n 1) []] [] 1 [] noBoons) } start)

||| At a door of another town.
doorIn : Nat -> List String -> Char -> Game
doorIn m rows c =
  let p = maybe (MkPos 0 0) id (head' (cellsOf c rows))
  in { floor := m, pos := p, visited := [(m, p)] } start

||| An old save: this save's text as version 8, with these lines put in.
asVersion8 : List (String, String) -> Game -> String
asVersion8 put g =
  unlines ("lambda-crawl save 8" :: mapMaybe line (drop 1 (lines (saveText g))))
  where
    line : String -> Maybe String
    line l = case words l of
      ("home" :: _) => Nothing
      (k :: _) => Just (maybe l (\v => k ++ " " ++ v) (lookup k put))
      [] => Just l

worldTownTests : List Result
worldTownTests =
  [ check "the world is 74 by 50" (Just (74, 50)) (map (\l => (l.width, l.height)) (getAt worldMap dun.floors))
  , check "eight towns, each with four doors and a gate on the world, and Raul a casino and a den too" [4, 4, 4, 4, 4, 4, 4, 6]
      (map (\b => length (filter (\((f, _), _) => Just f == map fst (lookup b dun.towns)) dun.facilities)) allBurgs)
  , check "every town's gate leads out to the world" [True, True, True, True, True, True, True, True]
      (map (\b => maybe False (\c => any (\(from, (to, _)) => from == c && to == worldMap) dun.links) (lookup b dun.towns)) allBurgs)
  , check "each town is its own place" (map Just allBurgs) [townOf dun townMap, townOf dun mareMap, townOf dun sahalMap, townOf dun nordMap, townOf dun karstMap, townOf dun garmMap, townOf dun seleneMap, townOf dun raulMap]
  , check "Sahal's shop sells the flame sword" [Gear FlameSword]
      (step (Buy 13) ({ gold := 900 } (doorIn sahalMap sahalRows 's'))).inventory
  , check "Linden's shop has nothing past its thirteen" [] (step (Buy 13) ({ gold := 500 } (atDoorOf 's'))).inventory
  , check "a night at an inn makes that town home" (Mare, Linden)
      ((step (Lodge Stables) (doorIn mareMap mareRows 'i')).home, (step (Lodge Stables) inn).home)
  , check "Return takes the party to the gate of home" (Just (mareMap, maybe (MkPos 0 0) snd (lookup Mare dun.towns)))
      (let g = step (CastOutside 5 Return Nothing) ({ home := Mare } (trained 5 4 4 (onFloor 2 (MkPos 9 9) North)))
       in Just (g.floor, g.pos))
  , check "a new start after a defeat begins at home" (karstMap, Karst)
      (let g = step Restart ({ mode := Defeated, home := Karst } start) in (g.floor, g.home))
  , check "the far regions have stronger monsters, and beasts of their own"
      ([Slime, GiantRat, Bat, Kobold], [Ogre, Wraith, Troll, Salamander, Golem, FireGiant], True, True)
      (monstersAt dun worldMap (MkPos 22 20), monstersAt dun worldMap (MkPos 64 42),
       elem Yeti (monstersAt dun worldMap (MkPos 64 4)), elem Lizardman (monstersAt dun worldMap (MkPos 5 30)))
  , check "the home town is saved" (Just Nord) (map (.home) (loadText dun (saveText ({ home := Nord } start))))
  , check "an old save outside moves to the region of the old world"
      (Just (worldMap, MkPos 22 20, [(worldMap, MkPos 22 20)], [((worldMap, MkPos 20 16), 5)], Linden))
      (map (\g => (g.floor, g.pos, g.visited, g.picked, g.home))
           (loadText dun (asVersion8 [("floor", "3"), ("pos", "4 8"), ("visited", "3,4,8 6,5,4"), ("picked", "3,2,4:5")] start)))
  , check "an old save in the town starts at Linden's gate"
      (Just (townMap, snd dun.town, North, [dun.town]))
      (map (\g => (g.floor, g.pos, g.facing, g.visited))
           (loadText dun (asVersion8 [("floor", "6"), ("pos", "5 4"), ("facing", "E"), ("visited", "6,5,4")] start)))
  ]

||| The site of a map that is a dungeon floor.
siteOf : Place -> Maybe Site
siteOf (Depth s _) = Just s
siteOf _ = Nothing

||| Where the link from a cell leads, if anywhere.
leadsTo : (Nat, Pos) -> Maybe (Nat, Pos)
leadsTo c = lookup c dun.links

||| The town's 'D' leads down into a dungeon.
belowTown : (Nat, List String) -> Bool
belowTown (m, rows) =
  case cellsOf 'D' rows of
    [p] => case leadsTo (m, p) of
             Just (f, _) => isJust (siteOf (placeOf dun f))
             Nothing => False
    _ => False

||| At the tavern of another town.
tavernIn : Nat -> List String -> Game
tavernIn m rows = doorIn m rows 'p'

||| One round against two tough skeletons, with these orders and items.
itemRound : List Order -> List Item -> Game -> Game
itemRound os items g = spellRound os ({ inventory := items } g)

isItemGone : Note -> Bool
isItemGone (ItemGone _ _) = True
isItemGone _ = False

isMemberHit : Note -> Bool
isMemberHit (Hit _ _ _) = True
isMemberHit _ = False

boonsOf : Game -> Maybe (List Nat, Bool, Bool)
boonsOf g = map (\b => (b.boons.hexed, b.boons.hasted, b.boons.blessed)) (inBattle g)

boonTests : List Result
boonTests =
  [ check "a potion for the hale stays in the bag" ([Potion], True)
      (let g = itemRound (UseItem Potion (Just 0) :: replicate 5 Parry) [Potion] ({ party $= map ({ hp := 99, maxHp := 99 }) } start)
       in (g.inventory, elem (Unneeded "アルド" Potion) g.notes))
  , check "an antidote for one who is not poisoned stays" [Antidote]
      (itemRound (UseItem Antidote (Just 1) :: replicate 5 Parry) [Antidote] ({ party $= map ({ hp := 99, maxHp := 99 }) } start)).inventory
  , check "the sanctuary halves encounters for all of its 100 steps" (99, 0, [SanctuaryFaded])
      (let g = { sanctuary := 100 } start
           g1 = step Forward g
           g9 = step Forward ({ sanctuary := 1 } g)
       in (g1.sanctuary, g9.sanctuary, take 1 g9.notes))
  , check "a night attack comes even in the sanctuary" True
      (all (\s => let g = step Bivouac ({ rng := fromSeed s, sanctuary := 50 } (onFloor 1 (MkPos 9 5) North))
                  in not (elem Ambushed g.notes) || isJust (inBattle g)) seeds)
  , check "the weakening lowers a group's guard for the battle" (Just ([0], False, False))
      (boonsOf (spellRound (replicate 5 Parry ++ [Cast Weaken Nothing]) (trained 5 3 2 start)))
  , check "the haste and the blessing last the battle" (Just ([], True, True))
      (boonsOf (spellRound [Parry, Parry, Cast Bless Nothing, Parry, Parry, Cast Haste Nothing]
                           (trained 2 3 2 (trained 5 4 2 start))))
  , check "a weakened group is hit more often, and a blessed party hits more often" (True, True)
      (let hitsWith : Boons -> Nat
           hitsWith bn = sum (map (\s => let (_, _, _, ns, _) = fightRound start.party
                                                 (MkBattle [MkGroup Golem [999] []] [Fight 0, Fight 0, Fight 0, Parry, Parry, Parry] 1 [] bn)
                                                 (fromSeed s)
                                         in length (filter isMemberHit ns)) seeds)
       in (hitsWith (MkBoons [0] False False) > hitsWith noBoons, hitsWith (MkBoons [] False True) > hitsWith noBoons))
  , check "the sanctuary is cast while exploring and fades" ([Sanctified, SpellCast "ゴウ" Sanctuary], 100, 99)
      (let g = step (CastOutside 2 Sanctuary Nothing) (trained 2 4 2 start)
       in (take 2 g.notes, g.sanctuary, (step Forward g).sanctuary))
  , check "no sanctuary in battle" False (battleSpell Sanctuary)
  , check "the sanctuary is saved" (Just 42)
      (map (.sanctuary) (loadText dun (saveText ({ sanctuary := 42 } start))))
  ]

itemTests : List Result
itemTests =
  [ check "a mana potion gives back 3 SP" (Just 3, [])
      (let g = step (UseOn ManaPotion 2) ({ inventory := [ManaPotion] } (trained 2 4 0 start))
       in (map (.sp) (memberAt 2 g.party), g.inventory))
  , check "a mana potion is not wasted on a fighter" ([NoNeed], [ManaPotion])
      (let g = step (UseOn ManaPotion 0) ({ inventory := [ManaPotion] } start) in (take 1 g.notes, g.inventory))
  , check "smelling salts cure paralysis" (Just False)
      (map (.paralyzed) (memberAt 0 (step (UseOn Restorative 0) ({ inventory := [Restorative] } (paralyse 0 start))).party))
  , check "the elixir heals fully and cures" (Just (12, False, False))
      (map (\c => (c.hp, c.poisoned, c.paralyzed))
           (memberAt 0 (step (UseOn Elixir 0) ({ inventory := [Elixir], party $= updateAt 0 ({ hp := 1 }) } (paralyse 0 (poison 0 start)))).party))
  , check "the return scroll takes the party home" (Just (townMap, []))
      (let g = step ReadScroll ({ inventory := [ReturnScroll] } (onFloor 1 (MkPos 9 5) North))
       in Just (g.floor, g.inventory))
  , check "no scroll, no return" [NoneLeft ReturnScroll] (take 1 (step ReadScroll (onFloor 1 (MkPos 9 5) North)).notes)
  , check "a potion in battle heals and is used up" (True, [])
      (let g = itemRound (UseItem Potion (Just 0) :: replicate 5 Parry) [Potion] ({ party $= updateAt 0 ({ hp := 1 }) } start)
       in (elem (UsedItem "アルド" Potion) g.notes, g.inventory))
  , check "the last potion is used only once" (True, [])
      (let g = itemRound (UseItem Potion (Just 0) :: UseItem Potion (Just 0) :: replicate 4 Parry) [Potion]
                 ({ party $= updateAt 0 ({ hp := 50, maxHp := 99 }) } start)
       in (any isItemGone g.notes, g.inventory))
  , check "no potion, no order" [NoneLeft Potion] (take 1 (step (Give (UseItem Potion (Just 0))) (fighting (MkBattle [MkGroup Skeleton [99] []] [] 1 [] noBoons) start)).notes)
  , check "the fire flask burns a whole group" True
      (all (\s => let g = itemRound (UseItem FireFlask Nothing :: replicate 5 Parry) [FireFlask] ({ rng := fromSeed s, party $= updateAt 0 ({ hp := 99, maxHp := 99 }) } start)
                  in length (filter isFoeHurt g.notes) == 2) seeds)
  , check "a smoke ball always escapes" (True, [])
      (all (\s => let g = itemRound (UseItem SmokeBall Nothing :: replicate 5 Parry) [SmokeBall] ({ rng := fromSeed s, party $= updateAt 0 ({ hp := 99, maxHp := 99 }) } start)
                  in isNothing (inBattle g)) seeds, (itemRound (UseItem SmokeBall Nothing :: replicate 5 Parry) [SmokeBall] start).inventory)
  , check "no smoke ball hides the party from the dragon" [NoFleeing]
      (take 1 (step (Give (UseItem SmokeBall Nothing)) ({ inventory := [SmokeBall] } (fighting (MkBattle [MkGroup Dragon [99] []] [] 1 [] noBoons) start))).notes)
  , check "the battle lists only the items for battle" [Potion, FireFlask]
      (battleStock ({ inventory := [Gear Sword, Potion, ReturnScroll, FireFlask, Potion] } start))
  , check "the new items are saved" (Just [ManaPotion, Restorative, Elixir, FireFlask, SmokeBall, ReturnScroll])
      (map (.inventory) (loadText dun (saveText ({ inventory := [ManaPotion, Restorative, Elixir, FireFlask, SmokeBall, ReturnScroll] } start))))
  , check "every shop sells salts, smoke balls and scrolls" True
      (all (\b => all (\i => elem i (shopStock b)) [Restorative, SmokeBall, ReturnScroll]) allBurgs)
  , check "no shop lists more than sixteen things, so the list fits" True (all (\b => length (shopStock b) <= 16) allBurgs)
  , check "the elixir is found, not sold" True (not (any (\b => elem Elixir (shopStock b)) allBurgs))
  , check "items in battle go through the menu" ((Nothing, ItemAlly 0 Potion), (Just (Core (Give (UseItem Potion (Just 1)))), NoMenu))
      (let g = { inventory := [Potion] } (fighting (MkBattle [MkGroup Skeleton [99] []] [] 1 [] noBoons) start)
       in (pick g (BattleItems 0) 0, pick g (ItemAlly 0 Potion) 1))
  ]

deliveryTests : List Result
deliveryTests =
  [ check "each town's board has its own quests" (9, 3, 3, 2, 3)
      (length (boardOf tavern), length (boardOf (tavernIn mareMap mareRows)), length (boardOf (tavernIn sahalMap sahalRows)),
       length (boardOf (tavernIn nordMap nordRows)), length (boardOf (tavernIn karstMap karstRows)))
  , check "every quest is on one board" True
      (sort (map show (concatMap (\(m, r) => boardOf (tavernIn m r))
                         [(townMap, townRows), (mareMap, mareRows), (sahalMap, sahalRows), (nordMap, nordRows), (karstMap, karstRows), (garmMap, garmRows), (seleneMap, seleneRows)]))
       == sort (map show allQuests))
  , check "another town's quest is not taken here" [QuestNotOffered FishToLinden]
      (take 1 (step (TakeQuest FishToLinden) tavern).notes)
  , check "Mare's board offers Mare's quests" (Just (Core (TakeQuest FishToLinden)), QuestBoard)
      (pick (tavernIn mareMap mareRows) QuestBoard 0)
  , check "a delivery is not done at home" [NoQuestDone]
      (take 1 (step ReportQuests (step (TakeQuest GoodsToMare) tavern)).notes)
  , check "but at the tavern it goes to" (150, [(GoodsToMare, 1)], True)
      (let g = step ReportQuests ({ quests := [(GoodsToMare, 0)], gold := 0 } (tavernIn mareMap mareRows))
       in (g.gold, g.questsDone, elem (QuestDone GoodsToMare 150 80) g.notes))
  , check "a hunt can be reported at any tavern" 100
      (step ReportQuests ({ quests := [(RatHunt, 10)], gold := 0 } (tavernIn karstMap karstRows))).gold
  , check "a delivery run comes back in 7 days, a letter does not" (True, False)
      (let g = { questsDone := [(GoodsToMare, 1), (ElderLetter, 1)], day := 8 } tavern
       in (offered g GoodsToMare, offered g ElderLetter))
  , check "deliveries are saved" (Just [(FisherNews, 0), (RatHunt, 2)])
      (map (.quests) (loadText dun (saveText ({ quests := [(FisherNews, 0), (RatHunt, 2)] } start))))
  , check "the limit is told as it is" "依頼は 5 つまでしか受けられない。" ((catalog Japanese).noteText QuestsFull)
  , check "the board shows where a delivery goes" "雑貨の荷運び  →マーレ"
      ((catalog Japanese).label (QuestName GoodsToMare) ++ "  " ++ (catalog Japanese).label (QuestShort GoodsToMare))
  ]

depthTests : List Result
depthTests =
  [ check "fourteen dungeons" 14 (length (nub (mapMaybe siteOf dun.places)))
  , check "each town has a dungeon below it" [True, True, True, True, True]
      (map belowTown
           [(townMap, townRows), (mareMap, mareRows), (sahalMap, sahalRows), (nordMap, nordRows), (karstMap, karstRows)])
  , check "the wide world has four new entrances, each to the first floor of its dungeon"
      [Just (Depth Shrine 0), Just (Depth FrostKeep 0), Just (Depth Castle 0), Just (Depth Volcano 0)]
      (map (\c => case cellsOf c world of
                    [p] => map (placeOf dun . fst) (leadsTo (worldMap, p))
                    _ => Nothing) (unpack "3456"))
  , check "the entrances land on the up stair" True
      (all (\((f, _), (g, q)) => not (isJust (siteOf (placeOf dun g))) || isJust (siteOf (placeOf dun f))
                                 || featureAt (floorAt g) q == UpStairs) dun.links)
  , check "the mummy and the death knight are undead" (True, True, False) (undead Mummy, undead DeathKnight, undead Golem)
  , check "the new monsters have 16 by 16 pictures" True
      (all (\k => length (sprite k) == 16 && all ((== 16) . length) (sprite k)) [Lizardman, Yeti, Mummy, Golem, DeathKnight, FireGiant])
  , check "Mare's shop sells coral mail" [Gear CoralMail]
      (step (Buy 14) ({ gold := 900 } (doorIn mareMap mareRows 's'))).inventory
  , check "only a fighter wields the rune blade" [Fighter] (filter (\c => canUse c RuneBlade) [Fighter, Thief, Priest, Mage])
  , check "the rune blade lies in the deepest room of the old castle" [Just (Depth Castle 2)]
      (map (\(f, _, _) => Just (placeOf dun f)) (filter (\(_, _, c) => case c.loot of
                                                                        Found (Unknown RuneBlade) => True
                                                                        _ => False) dun.chests))
  ]

storyTests : List Result
storyTests =
  [ check "a new game opens with the story" [Story 2, Story 1, Story 0] (take 3 (newGame dun names 1).notes)
  , check "so does a new start after a defeat" True (elem (Story 0) (step Restart ({ mode := Defeated } start)).notes)
  , check "the people stand on cells the party can reach" True
      (all (\((f, p), _) => elem (f, p) everywhere) dun.people)
  , check "the words are on plain cells the party can reach" True
      (all (\((f, p), _) => elem (f, p) everywhere && featureAt (floorAt f) p == Plain) dun.writings)
  , check "someone is pointed out on arriving" [AtPerson Elder] (take 1 (step Forward (inTown 3 6 West)).notes)
  , check "and talks of the orb until it is found" ([Talk Elder 0], [Talk Elder 1])
      (take 1 (step Interact (inTown 2 6 North)).notes, take 1 (step Interact ({ inventory := [Orb] } (inTown 2 6 North))).notes)
  , check "words on the wall are pointed out and read" ([WritingHere], [Inscription 0])
      (take 1 (step Forward (onFloor 0 (MkPos 1 8) East)).notes, take 1 (step Interact (onFloor 0 (MkPos 2 8) East)).notes)
  , check "a quest is taken at the tavern" ([(RatHunt, 0)], [QuestTaken RatHunt])
      (let g = step (TakeQuest RatHunt) tavern in (g.quests, take 1 g.notes))
  , check "only at the tavern" [NotHere Tavern] (take 1 (step (TakeQuest RatHunt) start).notes)
  , check "not twice" [QuestNotOffered RatHunt] (take 1 (step (TakeQuest RatHunt) (step (TakeQuest RatHunt) tavern)).notes)
  , check "nor once done" [QuestNotOffered LostCloak] (take 1 (step (TakeQuest LostCloak) ({ questsDone := [(LostCloak, 1)] } tavern)).notes)
  , check "five at a time" [QuestsFull]
      (take 1 (step (TakeQuest TrollHunt) (foldl (\g, q => step (TakeQuest q) g) tavern [RatHunt, BoneHunt, LostCloak, GoodsToMare, ElderLetter])).notes)
  , check "a won battle counts the monsters slain" True
      (all (\s => let g = huntOf GiantRat 2 RatHunt 0 s in isMode g /= "Exploring" || (g.quests == [(RatHunt, 2)] && elem (QuestProgress RatHunt 2) g.notes)) seeds
       && any (\s => isMode (huntOf GiantRat 2 RatHunt 0 s) == "Exploring") seeds)
  , check "up to the goal" True
      (all (\s => let g = huntOf GiantRat 2 RatHunt 9 s in isMode g /= "Exploring" || g.quests == [(RatHunt, 10)]) seeds)
  , check "other monsters do not count" True
      (all (\s => (huntOf Slime 2 RatHunt 0 s).quests == [(RatHunt, 0)]) seeds)
  , check "reaching B5 counts" (Just 1)
      (lookup DeepDescent (step Interact ({ quests := [(DeepDescent, 0)] } (onFloor labyrinthB4 (MkPos 1 7) North))).quests)
  , check "a quest done pays at the tavern" (100, [(BoneHunt, 3)], [(RatHunt, 1)], Just 60, True)
      (let g = step ReportQuests ({ quests := [(RatHunt, 10), (BoneHunt, 3)], gold := 0 } tavern)
       in (g.gold, g.quests, g.questsDone, map (.xp) (memberAt 0 g.party), elem (QuestDone RatHunt 100 60) g.notes))
  , check "the cloak is handed over" (250, [Potion], [(LostCloak, 1)])
      (let g = step ReportQuests ({ quests := [(LostCloak, 0)], gold := 0, inventory := [Gear Cloak, Potion] } tavern)
       in (g.gold, g.inventory, g.questsDone))
  , check "nothing to report" [NoQuestDone] (take 1 (step ReportQuests ({ quests := [(RatHunt, 3)] } tavern)).notes)
  , check "quests are saved" (Just ([(RatHunt, 4), (DeepDescent, 0)], [(BoneHunt, 3)]))
      (map (\g => (g.quests, g.questsDone)) (loadText dun (saveText ({ quests := [(RatHunt, 4), (DeepDescent, 0)], questsDone := [(BoneHunt, 3)] } start))))
  , check "an encounter meets each kind once; each kill counts" [(Slime, 1, 2), (Bat, 1, 0)]
      (foldl learn [] [Encounter [(Slime, 2), (Bat, 1), (Slime, 1)], Slain Slime, Slain Slime])
  , check "the tallies count battles, wins, kills, the fallen and the gold" (MkTally 1 1 0 2 1 0 15)
      (foldl tallyNote noTally [Encounter [(Slime, 1)], Slain Slime, Slain Slime, Fallen "a", Victory 4 10, FoundGold 5])
  , check "ten guardians, each on a dungeon's deepest floor" (10, True)
      (length guardianPosts, all (\(s, n, _, _) => isJust (floorOf s n) && isNothing (floorOf s (S n))) guardianPosts)
  , check "a guardian bars the way on its cell" True
      (let g = guardianStep RatKing start in elem (GuardianStands RatKing) g.notes && map (map (.kind)) (map (.groups) (inBattle g)) == Just [RatKing])
  , check "a slain guardian is gone for good" False
      (isJust (inBattle (guardianStep RatKing ({ bestiary := [(RatKing, 1, 1)] } start))))
  , check "the Spring's keeper sleeps until both fiends fall" (True, False, False)
      (let g0 = guardianStep SpringKeeper start
           g1 = guardianStep SpringKeeper ({ bestiary := [(Succubus, 1, 1)] } start)
       in (elem SpringSealed g0.notes, isJust (inBattle g0), isJust (inBattle g1)))
  , check "with both fiends slain the keeper fights" True
      (isJust (inBattle (guardianStep SpringKeeper ({ bestiary := [(Succubus, 2, 1), (Incubus, 1, 1)] } start))))
  , check "the second fiend's fall wakes the keeper" (True, True)
      (wonAll (\s => untilWon 10 (fighting (MkBattle [MkGroup Incubus [1] []] [] 1 [] noBoons)
                                   ({ rng := fromSeed s, bestiary := [(Succubus, 1, 1)] } start)))
              (\g => elem SpringAwakens g.notes))
  , check "and only that once" (True, True)
      (wonAll (\s => untilWon 10 (fighting (MkBattle [MkGroup Incubus [1] []] [] 1 [] noBoons)
                                   ({ rng := fromSeed s, bestiary := [(Succubus, 1, 1), (Incubus, 1, 1)] } start)))
              (\g => not (elem SpringAwakens g.notes)))
  , check "the fiends roam only the Spring" True
      (all (\(f, ks) => (elem Succubus ks || elem Incubus ks) == isSpring f) (zip [0 .. length dun.monsters] dun.monsters))
  , check "a succubus strikes men three times as hard, an incubus women" (True, True, True)
      (let hits : MonsterKind -> List (String, Int)
           hits = \k => concatMap (\s => mapMaybe (\n => case n of { FoeHit _ a d => Just (a, d); _ => Nothing })
                                                 (roundNotes (toughFoesOnly [MkGroup k [90, 90, 90] []] s))) seeds
           men = map (.name) (filter (\c => c.sex == Male) start.party)
           ofMen : (String, Int) -> Bool
           ofMen = \h => elem (fst h) men
           tripled : (String, Int) -> Bool
           tripled = \h => snd h `mod` 3 == 0 && snd h >= 3
       in ( not (null (hits Succubus))
          , all (\h => if ofMen h then tripled h else snd h <= 16) (hits Succubus)
          , all (\h => if ofMen h then snd h <= 16 else tripled h) (hits Incubus) ))
  , check "the fiends slain are kept by the save" (Just [(Succubus, 2, 1), (Incubus, 1, 1), (SpringKeeper, 1, 1)])
      (map (.bestiary) (loadText dun (saveText ({ bestiary := [(Succubus, 2, 1), (Incubus, 1, 1), (SpringKeeper, 1, 1)] } start))))
  , check "every new kind has a picture and a name in each language" True
      (all (\k => not (null (sprite k)) && (catalog English).monsterName k /= "" && (catalog Japanese).monsterName k /= ""
                  && length (sprite k) == length (sprite Slime))
           ([Succubus, Incubus] ++ map (\(_, _, _, k) => k) guardianPosts))
  , check "guardians and the dragon do not sleep; the undead ones stay undead" (False, False, True, True)
      (sleepy RatKing, sleepy Dragon, undead Pharaoh, sleepy Succubus)
  , check "the book tells all of a guardian once it falls" True
      (all (\(_, _, _, k) => guardian k) guardianPosts)
  , check "the book tells more at 1, 5 and 10 slain" [0, 1, 1, 2, 2, 3] (map loreLevel [0, 1, 4, 5, 9, 10])
  , check "the book and the tallies are saved" (Just ([(Bat, 3, 4), (Dragon, 1, 0)], MkTally 1 2 3 4 5 6 7))
      (map (\g => (g.bestiary, g.tally))
           (loadText dun (saveText ({ bestiary := [(Bat, 3, 4), (Dragon, 1, 0)], tally := MkTally 1 2 3 4 5 6 7 } start))))
  , check "a save of version 15 has an empty book" (Just ([], noTally))
      (map (\g => (g.bestiary, g.tally))
           (loadText dun (unlines ("lambda-crawl save 15" :: filter (\l => not (isPrefixOf "bestiary " l || isPrefixOf "tally " l))
                                                              (drop 1 (lines (saveText start)))))))
  , check "a save of version 6 has none" (Just ([], []))
      (map (\g => (g.quests, g.questsDone))
           (loadText dun (unlines ("lambda-crawl save 6" :: filter (\l => not (isPrefixOf "quests " l || isPrefixOf "done " l))
                                                             (drop 1 (lines (saveText ({ quests := [(RatHunt, 4)] } start))))))))
  , check "the tavern menu has the board and the report"
      [(Nothing, QuestBoard), (Just (Core ReportQuests), TavernMenu), (Just (Core (TakeQuest BoneHunt)), QuestBoard)]
      [pick tavern TavernMenu 4, pick tavern TavernMenu 5, pick tavern QuestBoard 1]
  , check "back from the board and the log" (TavernMenu, CampMenu) (back tavern QuestBoard, back start QuestLog)
  , check "a cheap quest comes back after 7 days" ([QuestNotOffered RatHunt], [QuestTaken RatHunt])
      (take 1 (step (TakeQuest RatHunt) ({ questsDone := [(RatHunt, 3)], day := 9 } tavern)).notes,
       take 1 (step (TakeQuest RatHunt) ({ questsDone := [(RatHunt, 3)], day := 10 } tavern)).notes)
  , check "the others never do" [QuestNotOffered TrollHunt]
      (take 1 (step (TakeQuest TrollHunt) ({ questsDone := [(TrollHunt, 1)], day := 50 } tavern)).notes)
  , check "the board counts the days" (3, 0) (daysUntilOffered ({ questsDone := [(RatHunt, 3)], day := 7 } tavern) RatHunt,
                                          daysUntilOffered ({ questsDone := [(TrollHunt, 1)], day := 7 } tavern) TrollHunt)
  , check "reporting again keeps one entry, with the new day" [(RatHunt, 12)]
      (step ReportQuests ({ quests := [(RatHunt, 10)], questsDone := [(RatHunt, 2)], day := 12 } tavern)).questsDone
  , check "the herbs grow on cells the party can reach" True (all (\c => elem c everywhere) dun.herbs)
  , check "herbs are pointed out and picked" ([HerbsHere], [PickedHerb], [Herb], [HerbsGone])
      (let at = { floor := worldMap, pos := MkPos 20 16, facing := North, visited := [(worldMap, MkPos 20 16)] } start
           g = step Interact at
       in (take 1 (step Forward (step Backward at)).notes, take 1 g.notes, g.inventory, take 1 (step Interact g).notes))
  , check "picking tells the herb quest" ([QuestProgress HerbGathering 2, PickedHerb], [PickedHerb])
      (let at = { floor := worldMap, pos := MkPos 20 16, inventory := [Herb] } start
       in (take 2 (step Interact ({ quests := [(HerbGathering, 0)] } at)).notes, take 2 (step Interact at).notes))
  , check "a repeatable quest done long ago is offered again, a one-off is not" (True, False)
      (let g = { questsDone := [(RatHunt, 1), (TrollHunt, 1)], day := 20 } tavern
       in (offered g RatHunt, offered g TrollHunt))
  , check "they grow back in 2 days" ([HerbsGone], [PickedHerb])
      (let at = { floor := worldMap, pos := MkPos 20 16, picked := [((worldMap, MkPos 20 16), 5)] } start
       in (take 1 (step Interact ({ day := 6 } at)).notes, take 1 (step Interact ({ day := 7 } at)).notes))
  , check "the herb quest counts herbs carried and takes 3" (Just (60, [Herb]))
      (let g0 = { quests := [(HerbGathering, 0)], gold := 0, inventory := [Herb, Herb, Herb, Herb] } tavern
       in if questProgress g0 HerbGathering /= 3 then Nothing else let g = step ReportQuests g0 in Just (g.gold, g.inventory))
  , check "a herb heals 3 to 6" True
      (all (\s => let g = step (HerbOn 0) ({ rng := fromSeed s, inventory := [Herb], party $= updateAt 0 ({ hp := 1 }) } start)
                  in maybe False (\c => c.hp >= 4 && c.hp <= 7) (memberAt 0 g.party) && null g.inventory) seeds)
  , check "a herb from the items" ((Nothing, ItemTarget Herb), (Just (Core (HerbOn 2)), ItemMenu))
      (pick ({ inventory := [Herb] } start) ItemMenu 0, pick start (ItemTarget Herb) 2)
  , check "herbs picked and quests done are saved with their days" (Just ([(HerbGathering, 4)], [((worldMap, MkPos 6 5), 3)], [Herb]))
      (map (\g => (g.questsDone, g.picked, g.inventory))
           (loadText dun (saveText ({ questsDone := [(HerbGathering, 4)], picked := [((worldMap, MkPos 6 5), 3)], inventory := [Herb] } start))))
  , check "a version 7 save's quests done date from day 1" (Just [(BoneHunt, 1)])
      (map (.questsDone) (loadText dun (unlines (map (\l => if isPrefixOf "done " l then "done BoneHunt" else l)
                                                     ("lambda-crawl save 7" :: filter (not . isPrefixOf "picked ") (drop 1 (lines (saveText start))))))))
  , check "progress is told" "ネズミ退治 3/10" ((catalog Japanese).noteText (QuestProgress RatHunt 3))
  ]

campTests : List Result
campTests =
  [ check "a night out: all SP back and a tenth of the HP" (Just (6, 2), [Camped 2])
      (let g = step Bivouac ({ party $= updateAt 2 ({ hp := 5, sp := 0 }) } town)
       in (map (\c => (c.hp, c.sp)) (memberAt 2 g.party), take 1 (reverse (take 2 g.notes))))
  , check "the day goes on" (2, 3)
      (let g = step Bivouac town in (g.day, (step Bivouac g).day))
  , check "at least 1 HP comes back, and never past the most" (Just 5, Just 12)
      (let g = step Bivouac ({ party $= updateAt 5 ({ hp := 4 }) } town)
       in (map (.hp) (memberAt 5 g.party), map (.hp) (memberAt 0 g.party)))
  , check "poison costs a tenth instead, never below 1" (Just 9, Just 1, True)
      (let g = step Bivouac (poison 1 (poison 0 ({ party $= updateAt 1 ({ hp := 1 }) . updateAt 0 ({ hp := 10 }) } town)))
       in (map (.hp) (memberAt 0 g.party), map (.hp) (memberAt 1 g.party), elem (PoisonAche "アルド") g.notes))
  , check "the paralysed and the dead do not change" (Just (3, 0), Just 0)
      (let g = step Bivouac (paralyse 2 ({ party $= updateAt 2 ({ hp := 3, sp := 0 }) . kill 0 } town))
       in (map (\c => (c.hp, c.sp)) (memberAt 2 g.party), map (.hp) (memberAt 0 g.party)))
  , check "outside the town, monsters come some nights" True
      (any (\s => let g = step Bivouac ({ rng := fromSeed s, encounterRate := 12 } start) in isFighting g && elem Ambushed g.notes) seeds)
  , check "an ambushed night is no rest and no new day" True
      (all (\s => let g = step Bivouac ({ rng := fromSeed s, encounterRate := 12, party $= updateAt 2 ({ sp := 0 }) } start)
                  in not (isFighting g) || (g.day == 1 && map (.sp) (memberAt 2 g.party) == Just 0)) seeds)
  , check "the encounter rate stays as it was" True
      (all (\s => (step Bivouac ({ rng := fromSeed s, encounterRate := 12 } start)).encounterRate == 12) seeds)
  , check "no monsters in the town at night" False
      (any (\s => isFighting (step Bivouac ({ rng := fromSeed s, encounterRate := 12 } town))) seeds)
  , check "a night at the inn is a day too" 2 (step (Lodge Stables) inn).day
  , check "the day is saved" (Just 4) (map (.day) (loadText dun (saveText ({ day := 4 } start))))
  , check "a save of version 4 starts on day 1" (Just 1)
      (map (.day) (loadText dun (unlines ("lambda-crawl save 4" :: filter (not . isPrefixOf "day ") (drop 1 (lines (saveText ({ day := 4 } start))))))))
  , check "the night is told" "野宿して一夜を明かした。3 日目の朝だ。" ((catalog Japanese).noteText (Camped 3))
  ]

tavernTests : List Result
tavernTests =
  [ check "a new character waits at the tavern" (6, ["リナ"], [Recruited "リナ"])
      (let g = step (Recruit Male "リナ" Human (standard Mage) Mage) tavern in (length g.party, map (.name) g.roster, take 1 g.notes))
  , check "a new character is level 1 with the HP of the class" (Just (1, 11, 11, 0))
      (map (\c => (c.level, c.hp, c.maxHp, c.sp)) (head' (step (Recruit Male "ガイ" Human (standard Fighter) Fighter) tavern).roster))
  , check "a new mage has spell points" (Just True)
      (map (\c => c.sp > 0) (head' (step (Recruit Male "リナ" Human (standard Mage) Mage) tavern).roster))
  , check "only at the tavern" [NotHere Tavern] (take 1 (step (Recruit Male "リナ" Human (standard Mage) Mage) town).notes)
  , check "names must be good" [[BadName], [BadName], [BadName], [BadName], [Recruited "abcdef"]]
      (map (\n => take 1 (step (Recruit Male n Human (standard Mage) Mage) tavern).notes) ["", "a|b", " ab", "abcdefg", "abcdef"])
  , check "names are not used twice" [NameTaken "アルド"] (take 1 (step (Recruit Male "アルド" Human (standard Thief) Thief) tavern).notes)
  , check "the tavern holds 12" [TavernFull]
      (take 1 (step (Recruit Male "x" Human (standard Mage) Mage) ({ roster := map (\n => recruit n Thief) ["a", "b", "c", "d", "e", "f"] } tavern)).notes)
  , check "the party is full at 6" [PartyFull]
      (take 1 (step (Join 0) ({ roster := [recruit "リナ" Mage] } tavern)).notes)
  , check "leaving and joining move a member" (["ベルカ", "ゴウ", "シオン", "ミラ", "ネロ", "アルド"], [])
      (let g = step (Join 0) (step (Leave 0) tavern) in (map (.name) g.party, map (.name) g.roster))
  , check "nobody able to act would be left" [LastMember]
      (take 1 (step (Leave 0) (paralyse 1 ({ party := take 2 (startingParty names) } tavern))).notes)
  , check "a party of one can explore" (1, True)
      (let g = step Forward ({ party := take 1 (startingParty names) } start) in (length g.party, not (isDefeated g)))
  , check "the waiting characters are saved" (Just ["リナ"])
      (map (map (.name) . (.roster)) (loadText dun (saveText (step (Recruit Male "リナ" Human (standard Mage) Mage) tavern))))
  , check "a save of version 3 loads with nobody waiting" (Just 0)
      (map (length . (.roster)) (loadText dun (unlines ("lambda-crawl save 3" :: drop 1 (lines (saveText start))))))
  , check "the tavern menu leads to the races, which roll the bonus" ((Nothing, RaceMenu), (Just (Core RollBonus), StatsMenu Elf (raceBase Elf)))
      (pick start TavernMenu 0, pick start RaceMenu 1)
  , check "the name is typed and accepted" (Just (Core (Recruit Male "ab" Human (standard Thief) Thief)), TavernMenu)
      (pick start (typeChar (const True) 'b' (typeChar (const True) 'a' (NameEntry Human (standard Thief) Thief Male ""))) 0)
  , check "spaces at the ends are dropped" (Just (Core (Recruit Male "ab" Human (standard Thief) Thief)), TavernMenu)
      (pick start (NameEntry Human (standard Thief) Thief Male " ab ") 0)
  , check "a name that would not fit is not typed" (NameEntry Human (standard Thief) Thief Male "ab")
      (typeChar (\s => length s <= 2) 'c' (NameEntry Human (standard Thief) Thief Male "ab"))
  , check "erasing a letter, then back to the sexes" (NameEntry Human (standard Thief) Thief Male "a", SexMenu Human (standard Thief) Thief)
      (erase (NameEntry Human (standard Thief) Thief Male "ab"), erase (NameEntry Human (standard Thief) Thief Male ""))
  , check "DEL is not a letter of a name" [BadName] (take 1 (step (Recruit Male "a\DEL" Human (standard Mage) Mage) tavern).notes)
  , check "menu keys go on past 9 with letters" ["1", "9", "a", "c"] (map pickKey [0, 8, 9, 11])
  , check "who may leave: someone able to act must stay" [False, True]
      (map (\i => canLeave i (kill 1 (take 2 (startingParty names)))) [0, 1])
  , check "HP levels: plain, yellow at half, red at a quarter" [0, 1, 1, 2, 2] (map (\h => hpLevel h 20) [11, 10, 6, 5, 1])
  , check "notes take the tone of the news they carry" [Harm, Strike, Boon, Glory, Quiet, Plain]
      (map noteTone [Fallen "a", Slain Slime, Healed "a" 3, Victory 10 5, Bumped, InTown])
  , check "the HP bar fills its share of the columns, one at least while alive" [7, 4, 1, 0]
      (map (\h => hpBar 7 h 16) [16, 9, 1, 0])
  , check "a name is cut by columns, a wide character kept whole" [("ab", "cd"), ("アル", "ド "), ("アル", "ド ")]
      [splitCols 2 "abcd", splitCols 4 "アルド ", splitCols 3 "アルド "]
  , check "the details of a member, and back" ((Nothing, Detail 2), DetailPick, (Nothing, DetailPick))
      (pick start DetailPick 2, back start (Detail 4), pick start DetailPick 7)
  , check "the history scrolls within the messages" [History 1, History 0, History 6, History 0]
      [scroll 1 20 (History 0), scroll (-3) 20 (History 2), scroll 50 20 (History 0), scroll 5 10 (History 0)]
  , check "a hundred messages are kept" 100
      (length (foldl (\g, _ => step Forward g) ({ facing := West } start) (replicate 120 ())).notes)
  , check "a picture placed at 32 is the old middle picture" True
      (all (\(x, y) => placedAt (MkPlaced (sprite Ogre) 8 6 32) x y == spriteAt (sprite Ogre) x y)
           [ (x, y) | x <- the (List Int) [0 .. 47], y <- the (List Int) [0 .. 39] ])
  , check "pictures of three groups fit the view, side by side" True
      (let ps = battleLayout (replicate 3 (sprite Slime))
       in all (\p => p.left >= 0 && p.left + p.side <= 48 && p.top + p.side == 38) ps
          && all id (zipWith (\p, q => p.left + p.side <= q.left) ps (drop 1 ps)))
  , check "the front group is drawn biggest" [28, 18] (map (.side) (battleLayout [sprite Slime, sprite Bat]))
  , check "a picture is rimmed on the clear cells beside it, not across corners" [".K.", "KgK", ".K."]
      (map pack (outlined (map unpack ["...", ".g.", "..."])))
  , check "a monster casts a shadow under its feet, not above them nor far aside" (True, False, False)
      (let ps = battleLayout [sprite Skeleton]
           foot = 6 + 32
       in (any (\y => shadowAt ps 24 y) [foot - 2 .. foot + 1], shadowAt ps 24 20, shadowAt ps 2 foot))
  , check "no picture, no shadow" False (any (\(x, y) => shadowAt [] x y) [(24, 38), (0, 0)])
  , check "a weapon's hit flashes the monster white, a miss nothing"
      (Just (Struck Slime (255, 255, 255)), Nothing)
      (flashOf [Hit "Ald" Slime 3, Encounter [(Slime, 2)]], flashOf [Miss "Ald" Slime])
  , check "a spell's hit flashes in the colour of the spell cast before it"
      [Just (Struck Bat (176, 232, 255)), Just (Struck Slime (255, 196, 96))]
      [ flashOf [FoeHurt Bat 4, FoeHurt Slime 2, SpellCast "Nero" Blizzard]
      , flashOf [FoeHurt Slime 5, SpellCast "Nero" FireBolt, Hit "Ald" Slime 1] ]
  , check "a monster's hit flashes the member's row" (Just "Ald")
      (woundedName (flashOf [FoeHit Ogre "Ald" 6]))
  , check "the dark rim stays dark in a flash" (True, False)
      (flashColor (255, 255, 255) 'K' == flashColor (255, 196, 96) 'K', flashColor (255, 255, 255) 'g' == flashColor (255, 196, 96) 'g')
  , check "every monster keeps its shape inside the rim" True
      (all (\k => map (map (\c => if c == 'K' then '.' else c)) (outlined (sprite k)) == sprite k) [Slime, Dragon, Bat, FireGiant])
  , check "notes are counted as they come" 3
      (let g = step Forward ({ facing := West } start) in g.told + 2 `minus` start.told)
  , check "join and leave by number" ((Just (Core (Join 1)), JoinMenu), (Just (Core (Leave 4)), LeaveMenu))
      (pick start JoinMenu 1, pick start LeaveMenu 4)
  ]

saveTests : List Result
saveTests =
  [ check "a save round-trips" (Just (saveText rich)) (map saveText (loadText dun (saveText rich)))
  , check "the loaded game keeps the opened lock and chest" (Just (Door, Plain))
      (map (\g => ( edgeAt (maybe emptyLevel id (memberAt 1 g.floors)) (MkPos 0 7) South
                   , featureAt (maybe emptyLevel id (memberAt 0 g.floors)) (MkPos 3 2) )) (loadText dun (saveText rich)))
  , check "the loaded game keeps the generator" (Just True) (map (\g => g.rng == fromSeed 99) (loadText dun (saveText rich)))
  , check "a new game round-trips" (Just (saveText start)) (map saveText (loadText dun (saveText start)))
  , check "a game in the town round-trips with the world's look" (Just (saveText town, True))
      (map (\g => (saveText g, isOutdoor (currentLevel g))) (loadText dun (saveText town)))
  , check "a game in the temple keeps the sandstone look" (Just (SandstoneFloor, SandstoneWall))
      (map (\g => (groundAt (currentLevel g) g.pos, barrierAt (currentLevel g) g.pos West)) (loadText dun (saveText ({ floor := templeB1, pos := MkPos 0 5 } start))))
  , check "the loaded game keeps wounds and spent SP" (Just (5, 1))
      (loadText dun (saveText rich) >>= \g => [| MkPair (map (.hp) (memberAt 0 g.party)) (map (.sp) (memberAt 2 g.party)) |])
  , check "a triumph is saved as a triumph" (Just True)
      (map (\g => case g.mode of { Triumph => True; _ => False }) (loadText dun (saveText ({ mode := Triumph } rich))))
  , check "a wipe is saved as a wipe" (Just True) (map isDefeated (loadText dun (saveText ({ mode := Defeated } rich))))
  , check "an empty save is refused" True (isNothing (loadText dun ""))
  , check "another version is refused" True (isNothing (loadText dun (edited (\ls => "lambda-crawl save 1" :: drop 1 ls))))
  , check "a map of another size is refused" True
      (isNothing (loadText dun (edited (\ls => let (a, b) = break (isPrefixOf "row ") ls in a ++ drop 1 b))))
  , check "a save from before the town was built still loads" (Just (saveText rich))
      (map saveText (loadText dun (edited (takeWhile (/= "map 6")))))
  , check "a position off the map is refused" True
      (isNothing (loadText dun (edited (map (\l => if l == "pos 2 3" then "pos 99 3" else l)))))
  , check "a broken member is refused" True
      (isNothing (loadText dun (edited (map (\l => if isPrefixOf "member" l then "member x" else l)))))
  ]

goldenOn : Level -> String -> Pos -> Dir -> Maybe (List (List Char)) -> IO Result
goldenOn lv file p d pic = do
  let path = "tests/golden/" ++ file ++ ".txt"
  r <- readFile path
  pure $ case r of
    Left e => MkResult ("golden " ++ file) False ("cannot read " ++ path ++ ": " ++ show e)
    Right s =>
      let actual = asciiViewWith baseView (viewBands viewDepth lv p d) pic
      in MkResult ("golden " ++ file) (lines s == actual)
                  ("picture differs; actual:\n" ++ unlines actual)

||| A small world with every kind of outdoor terrain.
testWorld : Level
testWorld =
  case parseWorld "test-world"
         [ "MMMMMMMMM"
         , "M,,T.~=~M"
         , "MT,T.~=~M"
         , "MT,T.~=~M"
         , "M.,..~=~M"
         , "Mhh....AM"
         , "M:A:.::AM"
         , "MMMMMMMMM" ] of
    Right lv => lv
    Left _ => MkLevel "broken" 0 0 [] rock

worldTests : List Result
worldTests =
  [ check "the test world parses" (9, 8) (testWorld.width, testWorld.height)
  , check "a blocked cell is walled in" (Wall, Wall) (edgeAt testWorld (MkPos 2 3) East, edgeAt testWorld (MkPos 4 3) West)
  , check "walkable cells are open to each other" Open (edgeAt testWorld (MkPos 2 4) North)
  , check "the edge of the world is a wall" Wall (edgeAt testWorld (MkPos 1 1) North)
  , check "ground and barriers come from the terrain" (ForestPath, Trees, DeepWater, Mountain)
      (groundAt testWorld (MkPos 2 4), barrierAt testWorld (MkPos 2 3) East, barrierAt testWorld (MkPos 6 4) East, barrierAt testWorld (MkPos 4 1) North)
  , check "indoors the look is rock" (StoneFloor, StoneWall) (groundAt level (MkPos 0 8), barrierAt level (MkPos 0 8) West)
  , check "an unknown terrain is refused" True (isLeft (parseWorld "bad" ["M@M"]))
  , check "the town is found" [MkPos 1 0] (cellsOf 'H' [".H."])
  ]

goldenWith : String -> Pos -> Dir -> Maybe (List (List Char)) -> IO Result
goldenWith file = goldenOn level file

eliteTests : List Result
eliteTests =
  [ check "the elite classes ask for several abilities" [True, True, True, True]
      [ qualifies Samurai (MkAbilities 12 10 3 12 10 3), qualifies Lord (MkAbilities 12 3 12 12 3 10)
      , qualifies Ninja (MkAbilities 11 11 11 11 11 11), qualifies Bishop (MkAbilities 3 12 12 3 3 3) ]
  , check "one point short is not enough" [False, False]
      [qualifies Samurai (MkAbilities 12 10 3 11 10 3), qualifies Ninja (MkAbilities 11 11 11 11 11 10)]
  , check "a samurai learns mage spells from level 4" ([], [FireBolt])
      (spellsOf (plainCharacter "a" Samurai 3 10 10 0 0), spellsOf (plainCharacter "a" Samurai 4 10 10 0 0))
  , check "a lord learns priest spells from level 4" [Heal]
      (spellsOf (plainCharacter "a" Lord 4 10 10 0 0))
  , check "a bishop learns both schools slowly" ([FireBolt, Heal], [FireBolt, IronSkin, Sleep, Heal, Prayer])
      (spellsOf (plainCharacter "a" Bishop 1 10 10 0 0), spellsOf (plainCharacter "a" Bishop 3 10 10 0 0))
  , check "a ninja and a fighter know no spells" (0, 0)
      (maxSp (plainCharacter "a" Ninja 9 10 10 0 0), maxSp (plainCharacter "a" Fighter 9 10 10 0 0))
  , check "a samurai's SP grow with the step reached" (0, 2, 7)
      (maxSp (plainCharacter "a" Samurai 3 10 10 0 0), maxSp (plainCharacter "a" Samurai 4 10 10 0 0), maxSp (plainCharacter "a" Samurai 9 10 10 0 0))
  , check "the elite classes use their kin's gear" [True, True, True, True, False, False]
      [canUse Samurai Sword, canUse Lord ChainMail, canUse Ninja ThiefDagger, canUse Bishop MageStaff, canUse Ninja ChainMail, canUse Bishop Sword]
  , check "each has a piece of its own" [True, False, True, False, True, False]
      [canUse Samurai Katana, canUse Fighter Katana, canUse Lord LordPlate, canUse Samurai LordPlate, canUse Ninja Shuriken, canUse Thief Shuriken]
  , check "a ninja without armour is harder to hit" (12 + 3, 12 + 2)
      (armourClass ({ abilities := MkAbilities 11 11 11 11 11 11 } (plainCharacter "a" Ninja 6 10 10 0 0)),
       armourClass ({ abilities := MkAbilities 11 11 11 11 11 11, worn := Just Leather } (plainCharacter "a" Ninja 6 10 10 0 0)))
  , check "a ninja disarms like a thief" (Just 1)
      (livingThief [plainCharacter "a" Fighter 1 10 10 0 0, plainCharacter "b" Ninja 1 10 10 0 0])
  , check "abilities grow on level ups, never past 18" True
      (let (c, ns, _) = gainXp 20000 ({ abilities := MkAbilities 17 8 8 12 10 9 } (plainCharacter "a" Fighter 1 10 10 0 0)) (fromSeed 3)
       in sum (abilityList c.abilities) > 64 && all (<= 18) (abilityList c.abilities)
          && any (\n => case n of
                          Grew _ _ => True
                          _ => False) ns)
  , check "a mage who becomes a fighter keeps the spells" (Fighter, 1, 0, [FireBolt, IronSkin, Sleep, FlameLance, Weaken], [OakStaff])
      (let (c, off) = changeClass Fighter ({ wielded := Just OakStaff } (plainCharacter "a" Mage 3 10 10 4 300))
       in (c.cls, c.level, c.xp, spellsOf c, off))
  , check "and has SP for them" True
      (let (c, _) = changeClass Fighter (plainCharacter "a" Mage 3 10 10 4 300) in maxSp c >= 4 && c.sp <= maxSp c)
  , check "the tavern changes a member who qualifies" (Just (Samurai, 1))
      (let g = { party $= updateAt 0 ({ abilities := MkAbilities 13 10 8 12 10 9 }) } tavern
       in map (\c => (c.cls, c.level)) (memberAt 0 (step (ChangeClass 0 Samurai) g).party))
  , check "but not one who falls short" (Just Fighter)
      (map (.cls) (memberAt 0 (step (ChangeClass 0 Ninja) tavern).party))
  , check "nor away from the tavern" (Just Fighter)
      (map (.cls) (memberAt 0 (step (ChangeClass 0 Samurai) ({ party $= updateAt 0 ({ abilities := MkAbilities 13 10 8 12 10 9 }) } start)).party))
  , check "gear the new class cannot use goes to the bag" True
      (let g = { party $= updateAt 0 ({ abilities := MkAbilities 13 10 8 12 10 9, worn := Just ChainMail }) } tavern
           g' = step (ChangeClass 0 Ninja) ({ party $= updateAt 0 ({ abilities := MkAbilities 11 11 11 11 11 11 }) } g)
       in map (.worn) (memberAt 0 g'.party) == Just Nothing && elem (Gear ChainMail) g'.inventory)
  , check "a ninja sometimes kills outright" True
      (let p = updateAt 0 ({ cls := Ninja, level := 15 }) start.party
       in any (\s => let (_, _, _, ns, _) = fightRound p (MkBattle [MkGroup Ogre [99] []] [Fight 0, Parry, Parry, Parry, Parry, Parry] 1 [] noBoons) (fromSeed s)
                     in any (\n => case n of
                                     Critical _ _ => True
                                     _ => False) ns) seeds)
  , check "but never the dragon" False
      (let p = updateAt 0 ({ cls := Ninja, level := 15 }) start.party
       in any (\s => let (_, _, _, ns, _) = fightRound p (MkBattle [MkGroup Dragon [999] []] [Fight 0, Parry, Parry, Parry, Parry, Parry] 1 [] noBoons) (fromSeed s)
                     in any (\n => case n of
                                     Critical _ _ => True
                                     _ => False) ns) seeds)
  , check "the save keeps the class and the spells kept" (Just (Bishop, [FireBolt, Heal, Raise]))
      (loadText dun (saveText ({ party $= updateAt 0 ({ cls := Bishop, learned := [FireBolt, Heal, Raise] }) } start))
         >>= \g => map (\c => (c.cls, c.learned)) (memberAt 0 g.party))
  , check "a version 10 save still loads" True
      (let v10 = unlines (map (\l => if l == "lambda-crawl save 11" then "lambda-crawl save 10" else l) (lines (saveText start)))
       in isJust (loadText dun v10))
  ]

appraiseTests : List Result
appraiseTests =
  [ check "an unknown piece shows only its slot and sells for an eighth" (187, 0)
      (sellPrice (Unknown Katana), sellPrice (Gear CursedBlade))
  , check "the shop identifies for half the price" (Just [Gear Katana], 250)
      (let g = step (Appraise 0) ({ gold := 1000, inventory := [Unknown Katana] } (atDoorOf 's'))
       in (Just g.inventory, g.gold))
  , check "only what is unknown is offered, once per kind" [Unknown Katana, Unknown Mithril]
      (unknowns [Potion, Unknown Katana, Gear Sword, Unknown Mithril, Unknown Katana])
  , check "a bishop identifies from the camp, sooner or later" True
      (let g = { party $= updateAt 2 ({ cls := Bishop, level := 9 }), inventory := [Unknown Shuriken] } start
       in any (\s => (step (BishopAppraise 0) ({ rng := fromSeed s } g)).inventory == [Gear Shuriken]) seeds)
  , check "without a bishop nothing happens" [Unknown Shuriken]
      (step (BishopAppraise 0) ({ inventory := [Unknown Shuriken] } start)).inventory
  , check "an unknown piece can be worn and is known then" (Just (Just Katana), [])
      (let g = step (EquipUnknown Katana 0) ({ party $= updateAt 0 ({ cls := Samurai }), inventory := [Unknown Katana] } start)
       in (map (.wielded) (memberAt 0 g.party), g.inventory))
  , check "a cursed piece will not come off" (Just (Just CursedBlade), True)
      (let g = step (Unequip 0 Hand) (step (EquipUnknown CursedBlade 0) ({ inventory := [Unknown CursedBlade] } start))
       in (map (.wielded) (memberAt 0 g.party), any (\n => case n of
                                                              StuckCursed _ _ => True
                                                              _ => False) g.notes))
  , check "nor be swapped for another" (Just (Just CursedBlade))
      (let g = step (Equip Sword 0) (step (EquipUnknown CursedBlade 0) ({ inventory := [Unknown CursedBlade, Gear Sword] } start))
       in map (.wielded) (memberAt 0 g.party))
  , check "the curse weakens the blow" True
      (maybe False (\c => attackBonus ({ wielded := Just CursedBlade } c) < attackBonus c) (memberAt 0 start.party))
  , check "the temple breaks the curse for 200 G" (Just Nothing, 100)
      (let g = { gold := 300, party $= updateAt 0 ({ wielded := Just CursedBlade }) } (atDoorOf 't')
           g' = step (Care 0) g
       in (map (.wielded) (memberAt 0 g'.party), g'.gold))
  , check "a cursed piece stays on through a change of class" (Just (Just CursedMail))
      (let (c, _) = changeClass Mage ({ worn := Just CursedMail } (plainCharacter "a" Fighter 3 10 10 0 0)) in Just c.worn)
  , check "the castle holds the katana and the lord's plate, unknown" True
      (all (\k => any (\(_, _, c) => case c.loot of
                                        Found (Unknown k') => k' == k
                                        _ => False) dun.chests) [Katana, LordPlate, Shuriken, CursedBlade, CursedMail])
  , check "unknown gear is saved as unknown" (Just [Unknown Katana, Gear Katana])
      (map (.inventory) (loadText dun (saveText ({ inventory := [Unknown Katana, Gear Katana] } start))))
  ]

||| The start, fighting these groups, with the party changed by `f`.
battleWith : Bits64 -> (List Character -> List Character) -> List Group -> Game
battleWith s f gs = { rng := fromSeed s, mode := Fighting (MkBattle gs [] 1 [] noBoons), party $= f } start

||| The feature of cell `p` on map `f` of the dungeon.
featureOn : Nat -> Pos -> Feature
featureOn f p = case drop f dun.floors of
                  (lv :: _) => featureAt lv p
                  [] => Plain

||| The cells of map `f` with one of these features.
cellsOf : List Feature -> Nat -> List Pos
cellsOf ks f = case drop f dun.floors of
                 (lv :: _) => concatMap (\k => findAll k lv) ks
                 [] => []

||| On the world map, on the cell that leads into this town.
outsideOf : Nat -> Game
outsideOf m =
  let p = maybe (MkPos 0 0) id (head' [q | ((f, q), (to, _)) <- dun.links, f == worldMap, to == m])
  in { floor := worldMap, pos := p, visited := [(worldMap, p)] } start

||| The party, all of this sex.
allOf : Sex -> Game -> Game
allOf x = { party $= map ({ sex := x }) }

||| At the tavern, with member 0 this old.
oldAtTavern : Nat -> Game
oldAtTavern y = { party $= updateAt 0 ({ age := 12 * y }) } tavern

||| A small floor with every puzzle of the manor, in place of map 36:
||| a lever at (0,0) works the portcullis east of it, plates 1-3 along the
||| top row raise the portcullis east of (0,1), the shutter floor (0,1)
||| drops it again, a cog door under (2,0) and a riddle door east of (2,1).
puzzleRows : List String
puzzleRows =
  [ "+-+-+-+-+"
  , "|lG1 2 3|"
  , "+ +-+K+-+"
  , "|xG. .Q.|"
  , "+-+-+-+-+" ]

puzzleLevel : Level
puzzleLevel = case parseLevel "puzzle" puzzleRows of
                Right l => l
                Left _ => currentLevel start

puzzleWiring : Dungeon -> Dungeon
puzzleWiring d =
  { switches := [ ((36, MkPos 0 0), Pulls [(MkPos 0 0, East)])
                , ((36, MkPos 3 0), Opens [(MkPos 0 1, East)])
                , ((36, MkPos 0 1), Shuts [(MkPos 0 1, East)]) ]
  , riddles := [((36, MkPos 2 1, East), (0, 1))], links := [] } d

puzzleAt : Pos -> Dir -> Game
puzzleAt p d =
  { floors $= updateAt 36 (const puzzleLevel), floor := 36, pos := p, facing := d, visited := [(36, p)]
  , dungeon $= puzzleWiring } start

edgeIn : Game -> Pos -> Dir -> Edge
edgeIn g p d = edgeAt (currentLevel g) p d

||| Play these commands in turn.
playAll : List Command -> Game -> Game
playAll cs g = foldl (flip step) g cs

||| Into the shutter room of the manor's first floor, through it by the
||| levers, and on past both portcullises.
manorThrough : Game
manorThrough =
  playAll [ Forward, Forward, Forward, Forward, Interact
          , TurnRight, Forward, Forward, Interact
          , TurnLeft, TurnLeft, Forward, TurnRight, Forward, Forward ]
          (onFloor 38 (MkPos 3 0) East)

||| A lever, plate or shutter floor, or a puzzle door, anywhere on map `f`.
hasPuzzle : Nat -> Bool
hasPuzzle f =
  let lv = floorAt f
  in any (\p => isPuzzle (featureAt lv p) || any (\d => elem (edgeAt lv p d) [Gate, CogDoor, RiddleDoor]) [North, East, South, West])
         [MkPos x y | y <- map cast [0 .. lv.height], x <- map cast [0 .. lv.width]]
  where
    isPuzzle : Feature -> Bool
    isPuzzle (Lever _) = True
    isPuzzle (Plate _ _) = True
    isPuzzle Shutter = True
    isPuzzle _ = False

isSlotStop : Note -> Bool
isSlotStop (SlotStop _ _) = True
isSlotStop _ = False

||| Spin until the watch comes, for at most `n` spins.
spinUntilRaid : Nat -> Game -> Game
spinUntilRaid Z g = g
spinUntilRaid (S k) g = case g.mode of
  Raided => g
  _ => spinUntilRaid k (step (Spin 10) g)

||| The jail's lower floor as an escape leaves it: plates down, the lever
||| pulled, portcullises shut, the chest opened.
messJail : Game -> Game
messJail g = { floors := updateAt 43 mess g.floors } g
  where
    messy : Char -> Char
    messy '1' = '5'
    messy '2' = '6'
    messy '3' = '7'
    messy '4' = '8'
    messy 'l' = 'j'
    messy 'g' = 'G'
    messy '$' = '.'
    messy c = c

    mess : Level -> Level
    mess lv = { grid := map (map messy) lv.grid } lv

||| Fight on with plain blows, for at most `n` rounds.
fightOut : Nat -> Game -> Game
fightOut Z g = g
fightOut (S k) g = if isFighting g then fightOut k (orders [Fight 0, Fight 0, Fight 0, Parry, Parry, Parry] g) else g

seedRange : List Bits64
seedRange = map cast (the (List Nat) [1 .. 300])

||| The first seed from 1 to 300 for which `ok` holds of the game after `c`.
seeded : (Game -> Bool) -> Command -> Game -> Maybe Game
seeded ok c g = find ok (map (\s => step c ({ rng := fromSeed s } g)) seedRange)

isCollapse : Note -> Bool
isCollapse (Collapsed _ _ _) = True
isCollapse _ = False

hasNote : (Note -> Bool) -> Game -> Bool
hasNote f g = any f (take 3 g.notes)

isShot : Note -> Bool
isShot (Shot _) = True
isShot _ = False

isClick : Note -> Bool
isClick (Click _ _) = True
isClick _ = False

withVit : Int -> Character -> Character
withVit v c = { abilities := { vit := v } c.abilities } c

||| Pull the trigger `n` times on one run of the rng, the first member
||| always raised again, counting the bullets.
pulls : Nat -> Game -> Nat -> Nat
pulls Z _ k = k
pulls (S n) g k =
  let g' = step (Trigger 0 10) ({ mode := Exploring, gold := 5000, pulledOn := 0, party $= updateAt 0 ({ hp := 10 }) } g)
  in pulls n g' (if any isShot (take (g'.told `minus` g.told) g'.notes) then S k else k)

||| Each element with its index.
mapIndexed : (Nat -> a -> b) -> List a -> List b
mapIndexed f = go 0
  where
    go : Nat -> List a -> List b
    go _ [] = []
    go i (x :: xs) = f i x :: go (S i) xs

||| A party that wins any fight at once.
mighty : Game -> Game
mighty = { party $= map strong }
  where
    strong : Character -> Character
    strong c = { level := 30, hp := 900, maxHp := 900, abilities := { str := 25, agi := 25 } c.abilities } c

||| The lines of a save written as an older version; `Nothing` if the
||| header to rewrite is not there, so a missed version bump fails.
asVersion : Nat -> List String -> Maybe String
asVersion v ls =
  if elem header ls
    then Just (unlines (map (\l => if l == header then "lambda-crawl save " ++ show v else l) ls))
    else Nothing

||| The time of day.
clockTests : List Result
clockTests =
  let outside = { encounterRate := 0 } (onFloor worldMap (snd (maybe (worldMap, MkPos 0 0) id (lookup (gateOf dun Linden) dun.links))) South)
      shop = atDoorOf 's'
  in
  [ check "the parts of the day" [Night, Dawn, Day, Day, Dusk, Night, Night]
      (map phaseOf [0, 300, 480, 1019, 1020, 1140, 1439])
  , check "the clock reads hours and minutes" ["00:00", "08:05", "23:59"] (map clockText [0, 485, 1439])
  , check "a new game starts at eight in the morning" 480 start.clock
  , check "a step in the town takes 2 minutes" 482 (step Forward ({ facing := South } shop)).clock
  , check "a step in the world takes 20 minutes" [500]
      (map (.clock) (take 1 (filter (\g => g.pos /= outside.pos)
                                    (map (\d => step Forward ({ facing := d } outside)) [North, East, South, West]))))
  , check "past midnight the day turns" (10, 3)
      (let g = tick 20 ({ clock := 1430, day := 2 } start) in (g.clock, g.day))
  , check "under the sky the dusk is told" [PhaseTurned Dusk]
      (take 1 (tick 10 ({ clock := 1015 } shop)).notes)
  , check "underground it is not" False
      (any (== PhaseTurned Dusk) (tick 10 ({ clock := 1015 } (onFloor 0 (MkPos 0 8) North))).notes)
  , check "the shop and the temple shut at night, the inn and the tavern never"
      [True, False, True, False, True, True, False, True]
      [isOpen Shop 600, isOpen Shop 1200, isOpen Chapel 300, isOpen Chapel 0, isOpen Inn 0, isOpen Tavern 1300, isOpen Casino 600, isOpen Den 1100]
  , check "at a shut shop nothing is sold" [NotHere Shop] (take 1 (step (Buy 0) ({ clock := 1200, gold := 500 } shop)).notes)
  , check "knocking at a shut door tells it is shut" [Closed Shop] (take 1 (step Knock ({ clock := 1200 } shop)).notes)
  , check "a night at the inn wakes at six" (360, 2)
      (let g = step (Lodge Stables) ({ clock := 1300, gold := 100 } inn) in (g.clock, g.day))
  , check "so does a night in the camp" (360, 2)
      (let g = step Bivouac ({ clock := 1300, encounterRate := 0 } (onFloor 0 (MkPos 0 8) North)) in (g.clock, g.day))
  , check "abed after midnight, the party wakes the same day" (360, 2)
      (let g = step (Lodge Stables) ({ clock := 60, day := 2, gold := 100 } inn) in (g.clock, g.day))
  , check "so in the camp" (360, 2)
      (let g = step Bivouac ({ clock := 60, day := 2, encounterRate := 0 } (onFloor 0 (MkPos 0 8) North)) in (g.clock, g.day))
  , check "the night brings ghouls, and werewolves where the beasts are strong" ([Ghoul], [Ghoul, Werewolf])
      (nightKinds [Slime, Bat], nightKinds [Ogre, Troll])
  , check "the clock is saved" (Just 1234) (map (.clock) (loadText dun (saveText ({ clock := 1234 } start))))
  , check "a save of version 14 starts at eight" (Just 480)
      (map (.clock) (asVersion 14 (filter (not . isPrefixOf "clock") (lines (saveText ({ clock := 1234 } start)))) >>= loadText dun))
  ]

||| At 20:00, when the casino and the den are open.
atNight : Game -> Game
atNight = { clock := 1200 }

||| Walk `n` steps forward and back on the world's road west of Linden.
pace : Nat -> Game -> Game
pace Z g = g
pace (S k) g = pace k (step TurnLeft (step TurnLeft (step Forward g)))

||| Raul's den: the drinking contest, the arena and Russian roulette.
denTests : List Result
denTests =
  let den = { gold := 5000 } (atNight (doorIn raulMap raulRows 'u'))
      fell = seeded (hasNote isCollapse) (Drink 0) den
      sipped = seeded (\g => not (hasNote isCollapse g)) (Drink 0) den
      late = seeded (hasNote isCollapse) (Drink 0) ({ bout := Just (0, 6) } den)
      shot = seeded (hasNote isShot) (Trigger 0 100) den
      clicked = seeded (hasNote isClick) (Trigger 0 100) den
      entered = step ArenaEnter (mighty den)
      won1 = fightOut 30 entered
      lost = fightOut 60 (step ArenaNext ({ arena := 4, purse := 1500, party $= map ({ hp := 1, maxHp := 1 }) } den))
  in
  [ check "the den is a door of Raul" (Just Den) (facilityHere den)
  , check "the chance to fall grows with the cups and shrinks with vitality" (15, 45, 5, 95, 29)
      (let c = withVit 10 (recruit "A" Fighter)
       in (drinkChance 1 c, drinkChance 3 c, drinkChance 1 (withVit 18 c),
           drinkChance 8 (withVit 3 c), drinkChance 3 (withVit 18 c)))
  , check "the prizes" [40, 60, 90, 130, 180, 250, 350, 500] (map drinkPrize [1 .. 8])
  , check "a cup that stays down costs the entry and starts the bout" (Just (4950, Just (0, 1)))
      (map (\g => (g.gold, g.bout)) sipped)
  , check "stopping pays the prize" (Just (4990, Nothing, True))
      (map (\g => let g' = step StopDrinking g in (g'.gold, g'.bout, elem (DrinkPaid 40) g'.notes)) sipped)
  , check "a fall loses the prize and leaves the drinker at 1 HP, paralysed" (Just (4950, Nothing, 1, True))
      (map (\g => (g.gold, g.bout, maybe 0 (.hp) (head' g.party), maybe False (.paralyzed) (head' g.party))) fell)
  , check "a fall from the seventh cup on kills" (Just 0) (map (\g => maybe 1 (.hp) (head' g.party)) late)
  , check "the eighth cup ends the contest and pays" (Just (5500, Nothing))
      (map (\g => (g.gold, g.bout)) (seeded (\g => not (hasNote isCollapse g)) (Drink 0) ({ bout := Just (0, 7) } den)))
  , check "walking away gives up the bout" Nothing
      (map (\g => (step Forward ({ facing := South } g)).bout) sipped >>= id)
  , check "the den's games are played only at its door" [NotHere Den]
      (take 1 (step (Drink 0) ({ gold := 500 } (atNight (doorIn raulMap raulRows 'c')))).notes)
  , check "the bullet kills and takes the stake" (Just (4900, 0))
      (map (\g => (g.gold, maybe 1 (.hp) (head' g.party))) shot)
  , check "an empty chamber pays four times the stake" (Just 5300) (map (.gold) clicked)
  , check "about one chamber in six holds the bullet, over 600 pulls" True
      (let n = pulls 600 den 0 in n >= 80 && n <= 120)
  , check "Russian roulette is played once a day" ([PulledToday], True)
      (maybe ([], False) (\g => let g' = step (Trigger 0 10) g in (take 1 g'.notes, g'.gold == g.gold)) clicked)
  , check "and again the next day" True
      (maybe False (\g => let g' = step (Trigger 0 10) ({ day $= S } g) in hasNote isClick g' || hasNote isShot g') clicked)
  , check "the day of the last pull is saved" (Just 4) (map (.pulledOn) (loadText dun (saveText ({ pulledOn := 4 } start))))
  , check "the arena pays no experience and no gold of its own" (True, True)
      (all (\(a, b) => a.xp == b.xp) (zip won1.party (mighty den).party), won1.gold == 4800)
  , check "a bullet for the last one standing is a wipe" (Just True)
      (map isDefeated (seeded (hasNote isShot) (Trigger 0 10) ({ party $= mapIndexed (\i, c => if i == 0 then c else { hp := 0 } c) } den)))
  , check "so is a fall when nobody else can act" (Just True)
      (map isDefeated (seeded (hasNote isCollapse) (Drink 0) ({ party $= mapIndexed (\i, c => if i == 0 then c else { hp := 0 } c) } den)))
  , check "the arena wants the fee and everyone fit" ([TooPoor 200], [NotAllFit])
      (take 1 (step ArenaEnter ({ gold := 100 } den)).notes,
       take 1 (step ArenaEnter ({ party $= updateAt 1 ({ hp := 0 }) } den)).notes)
  , check "entering pays and starts the first round" (True, 1, 4800, Just [Kobold])
      (isFighting entered, entered.arena, entered.gold, map (map (.kind) . (.groups)) (inBattle entered))
  , check "a round won adds to the purse" ("Exploring", 1, 150) (isMode won1, won1.arena, won1.purse)
  , check "taking the purse pays it" (4950, 0) (let g = step ArenaQuit won1 in (g.gold, g.arena))
  , check "the next round is the second" (Just [Ogre, Skeleton])
      (map (map (.kind) . (.groups)) (inBattle (step ArenaNext won1)))
  , check "the fifth round won pays 3000 and ends the arena" (7800, 0, True)
      (let g = fightOut 30 (step ArenaNext ({ arena := 4, purse := 1500 } won1)) in (g.gold, g.arena, elem (ArenaChampion 3000) g.notes))
  , check "a lost round is no wipe: all carried out at 1 HP, the purse gone" ("Exploring", 0, 0, True, True)
      (isMode lost, lost.arena, lost.purse, all (\c => c.hp >= 1) lost.party, elem ArenaLost lost.notes)
  , check "walking away between rounds gives up the purse" (0, 0)
      (let g = step Forward ({ facing := South } won1) in (g.arena, g.purse))
  ]

||| Raids, the jail and the ban.
raidTests : List Result
raidTests =
  let casino = { gold := 100000 } (atNight (doorIn raulMap raulRows 'c'))
      raided = spinUntilRaid 400 casino
      outside = maybe (worldMap, MkPos 0 0) id (lookup (gateOf dun Raul) dun.links)
      jailedG = step Surrender ({ gold := 1001 } raided)
      fought = step Resist raided
      fled = orders (UseItem SmokeBall Nothing :: replicate 5 Parry) ({ inventory := [SmokeBall] } fought)
  in
  [ check "sooner or later the watch raids the casino" ("Raided", [RaidCome])
      (isMode raided, take 1 raided.notes)
  , check "in a raid nothing but resisting or giving in is done" (raided.pos, raided.gold, "Raided")
      (let g = step (Spin 10) (step Forward raided) in (g.pos, g.gold, isMode g))
  , check "giving in costs half the gold and puts the party in the jail's cell" (43, MkPos 1 1, 501, "Exploring", [Imprisoned 500])
      (jailedG.floor, jailedG.pos, jailedG.gold, isMode jailedG, take 1 jailedG.notes)
  , check "the jail's cell is on its lower floor" (Just (43, MkPos 1 1)) (jailCell dun)
  , check "a second stay starts the jail afresh, but an opened chest stays open"
      (Just (map (map (\c => if c == '$' then '.' else c)) (floorAt 43).grid))
      (let again = step Surrender ({ mode := Raided } (messJail jailedG))
       in map (.grid) (getAt 43 again.floors))
  , check "no return scroll works in the jail" [ReturnJammed]
      (take 1 (step ReadScroll ({ inventory := [ReturnScroll] } jailedG)).notes)
  , check "a wrong answer at the jail's riddle door calls the watch" (Just [Watchman])
      (map (map (.kind) . (.groups)) (inBattle (step (Answer 0) (onFloor 43 (MkPos 9 9) East))))
  , check "the jail's up stair leads out beside Raul" outside
      (let g = step Interact (onFloor 42 (MkPos 0 0) North) in (g.floor, g.pos))
  , check "resisting is a fight with the watch" (True, True, True)
      (isFighting fought, fought.resisting, maybe False (all (\gr => gr.kind == Watchman) . (.groups)) (inBattle fought))
  , check "a fight with the watch is saved as the raid" (Just "Raided")
      (map isMode (loadText dun (saveText fought)))
  , check "running from the watch takes the party out of Raul, barred for seven days"
      (outside, raided.day + 7, False, True)
      ((fled.floor, fled.pos), fled.banned, fled.resisting, elem FledTown fled.notes)
  , check "the gate is shut to the party while the ban lasts" (worldMap, [BannedGate 7])
      (let g = step Interact fled in (g.floor, take 1 g.notes))
  , check "and opens when it is over" raulMap
      (step Interact ({ day := fled.banned } fled)).floor
  , check "the ban is saved" (Just 9)
      (map (.banned) (loadText dun (saveText ({ banned := 9 } start))))
  , check "a save of version 12 has no ban and no raid" (Just (0, "Exploring"))
      (map (\g => (g.banned, isMode g))
           (asVersion 12 (filter (not . isPrefixOf "banned") (lines (saveText start))) >>= loadText dun))
  ]

||| Raul's casino.
casinoTests : List Result
casinoTests =
  let casino = { gold := 1000 } (atNight (doorIn raulMap raulRows 'c'))
      card : Nat -> Suit -> Card
      card = MkCard
      hand : List (Nat, Suit) -> HandRank
      hand = rankHand . map (\(r, s) => MkCard r s)
      dealt = step (Deal 50) casino
  in
  [ check "the slots pay back 993 of every 1000 staked" 993
      (sum [slotPay [a, b, c] | a <- reel, b <- reel, c <- reel])
  , check "three sevens pay fifty, two cherries two" (50, 2, 0)
      (slotPay [Seven, Seven, Seven], slotPay [Cherry, Bell, Cherry], slotPay [Cherry, Cherry, Bell] `minus` 2)
  , check "every roulette bet pays back 36 of every 37"
      [36, 36, 36, 36, 36, 36]
      (map (\b => sum (map (wheelPay b) [0 .. 36])) [OnRed, OnBlack, OnOdd, OnEven, OnNumber 7, OnNumber 36])
  , check "zero is no colour and neither odd nor even" [0, 0, 0, 0, 36]
      (map (\b => wheelPay b 0) [OnRed, OnBlack, OnOdd, OnEven] ++ [wheelPay (OnNumber 17) 17])
  , check "poker hands are ranked"
      [RoyalFlush, StraightFlush, FourOfAKind, FullHouse, Flush, Straight, Straight, ThreeOfAKind, TwoPair, JacksOrBetter, NoHand, NoHand]
      [ hand [(10, Hearts), (11, Hearts), (12, Hearts), (13, Hearts), (14, Hearts)]
      , hand [(5, Clubs), (6, Clubs), (7, Clubs), (8, Clubs), (9, Clubs)]
      , hand [(9, Clubs), (9, Hearts), (9, Spades), (9, Diamonds), (2, Clubs)]
      , hand [(3, Clubs), (3, Hearts), (3, Spades), (12, Diamonds), (12, Clubs)]
      , hand [(2, Spades), (7, Spades), (9, Spades), (11, Spades), (13, Spades)]
      , hand [(14, Clubs), (2, Hearts), (3, Spades), (4, Diamonds), (5, Clubs)]
      , hand [(10, Clubs), (11, Hearts), (12, Spades), (13, Diamonds), (14, Clubs)]
      , hand [(4, Clubs), (4, Hearts), (4, Spades), (12, Diamonds), (2, Clubs)]
      , hand [(4, Clubs), (4, Hearts), (6, Spades), (6, Diamonds), (2, Clubs)]
      , hand [(11, Clubs), (11, Hearts), (6, Spades), (8, Diamonds), (2, Clubs)]
      , hand [(10, Clubs), (10, Hearts), (6, Spades), (8, Diamonds), (2, Clubs)]
      , hand [(12, Clubs), (13, Hearts), (14, Spades), (2, Diamonds), (3, Clubs)] ]
  , check "the 8/5 table" [0, 1, 2, 3, 4, 5, 8, 25, 50, 250]
      (map pokerPay [NoHand, JacksOrBetter, TwoPair, ThreeOfAKind, Straight, Flush, FullHouse, FourOfAKind, StraightFlush, RoyalFlush])
  , check "the deal is ten different cards" 10 (length (nub (fst (drawCards 10 (fromSeed 5)))))
  , check "holding all five keeps the hand, holding none takes the spare five"
      (True, True)
      (let cs = fst (drawCards 10 (fromSeed 9))
       in (drawHand (replicate 5 True) cs == take 5 cs, drawHand (replicate 5 False) cs == drop 5 cs))
  , check "a spin takes the stake and pays what the reels show"
      True
      (let g = step (Spin 100) casino
       in case filter isSlotStop g.notes of
            (SlotStop ss won :: _) => g.gold == (1000 `minus` 100) + won && won == 100 * slotPay ss
            _ => False)
  , check "the casino's games are played only at its door" (1000, [NotHere Casino])
      (let g = step (Spin 10) ({ gold := 1000 } (doorIn raulMap raulRows 'i')) in (g.gold, take 1 g.notes))
  , check "no stake above the gold on hand" (40, [TooPoor 50])
      (let g = step (Wheel 50 OnRed) ({ gold := 40 } casino) in (g.gold, take 1 g.notes))
  , check "nor a stake the table does not take" 1000 (step (Spin 7) casino).gold
  , check "a deal takes the stake and keeps ten cards" (950, 10, 50) (dealt.gold, length dealt.hand, dealt.stake)
  , check "only one hand at a time" (950, dealt.hand) (let g = step (Deal 50) dealt in (g.gold, g.hand))
  , check "the draw pays by the table and clears the table"
      True
      (let g = step (Draw [True, False, True, False, True]) dealt
       in case g.notes of
            (PokerShow cs r won :: _) => g.gold == 950 + won && won == 50 * pokerPay r && r == rankHand cs && null g.hand
            _ => False)
  , check "the wheel pays what the pocket pays the bet"
      True
      (let g = step (Wheel 10 OnBlack) casino
       in case g.notes of
            (WheelStop k won :: _) => g.gold == 990 + won && won == 10 * wheelPay OnBlack k
            _ => False)
  , check "a stake too high is not taken from the menu" (Nothing, PokerBet) (pick ({ gold := 30 } casino) PokerBet 1)
  , check "the hold menu toggles a card and draws on the sixth" ((Nothing, PokerHold [False, True, False, False, False]), Just (Core (Draw [True, False, False, False, False])))
      (pick dealt (PokerHold (replicate 5 False)) 1, fst (pick dealt (PokerHold [True, False, False, False, False]) 5))
  , check "a typed number goes on the wheel" (Just (Core (Wheel 100 (OnNumber 17))), Nothing)
      (fst (pick casino (RouletteNumber 100 "17") 0), fst (pick casino (RouletteNumber 100 "37") 0))
  ]

manorTests : List Result
manorTests =
  [ check "the manor's door is on the world" (Just (38, MkPos 0 0))
      (lookup (worldMap, MkPos 66 22) dun.links)
  , check "the shutter floor shuts the party in" (MkPos 5 0, Gate, True)
      (let g = playAll [Forward, Forward] (onFloor 38 (MkPos 3 0) East)
       in (g.pos, edgeAt (currentLevel g) (MkPos 4 0) West, elem ShutIn g.notes))
  , check "two levers open the way on, but shut the way back" (MkPos 9 1, Gate)
      (manorThrough.pos, edgeAt (currentLevel manorThrough) (MkPos 4 0) West)
  , check "the way back: a lever again, then round the shutter floor" (MkPos 3 0)
      ((playAll [ TurnLeft, TurnLeft, Forward, Forward, TurnRight, Forward, Interact
                , TurnLeft, Forward, TurnLeft, Forward, TurnRight, Forward, Forward
                , TurnRight, Forward, TurnLeft, Forward ] manorThrough).pos)
  , check "the plates of the second floor, in order, raise its portcullis" (Open, True)
      (let g = playAll [ Forward, TurnLeft, Forward, TurnRight, Forward, Forward
                       , TurnRight, Forward, Forward, TurnRight, Forward, Forward ] (onFloor 39 (MkPos 4 5) East)
       in (edgeAt (currentLevel g) (MkPos 8 5) West, elem PlatesDone g.notes))
  , check "the plates out of order do not" (Gate, True)
      (let g = playAll [Forward, Forward, Forward, TurnRight, Forward] (onFloor 39 (MkPos 4 5) East)
       in (edgeAt (currentLevel g) (MkPos 8 5) West, elem PlatesReset g.notes))
  , check "the riddle of the second floor guards the brass cog" True
      (elem BrassCog (playAll [Answer 1, Forward, Interact] (onFloor 39 (MkPos 1 0) West)).inventory)
  , check "the cog door of the third floor" (MkPos 12 6, MkPos 12 5)
      ((step Forward (onFloor 40 (MkPos 12 6) North)).pos,
       (step Forward ({ inventory := [BrassCog] } (onFloor 40 (MkPos 12 6) North))).pos)
  , check "no return scroll works in the manor, and none is spent" (38, MkPos 5 5, [ReturnJammed], [ReturnScroll])
      (let g = step ReadScroll ({ inventory := [ReturnScroll] } (onFloor 38 (MkPos 5 5) North))
       in (g.floor, g.pos, take 1 g.notes, g.inventory))
  , check "nor the spell, and no SP goes" (38, [ReturnJammed])
      (let g0 = { party $= updateAt 5 ({ learned := [Return], sp := 20 }) } (onFloor 38 (MkPos 5 5) North)
           g = step (CastOutside 5 Return Nothing) g0
       in (g.floor, take 1 g.notes))
  , check "Karst asks for four automatons" (Just Automaton, 4, Karst)
      (quarry AutomatonHunt, questGoal AutomatonHunt, questFrom AutomatonHunt)
  , check "no puzzle cell or puzzle door outside the manor and the jail, and some on each of their floors" ([], [38, 39, 40, 42, 43])
      (filter hasPuzzle ([0 .. 37] ++ [41]), filter hasPuzzle [38, 39, 40, 42, 43])
  , check "the riddle doors: one on the manor's second floor, two on its third, one in the jail" [(39, 0), (40, 1), (40, 2), (43, 3)]
      (sort (nub (map (\((f, _, _), (n, _)) => (f, n)) dun.riddles)))
  ]

puzzleTests : List Result
puzzleTests =
  [ check "a portcullis down bars the way" (MkPos 0 0, [GateShut])
      (let g = step Forward (puzzleAt (MkPos 0 0) East) in (g.pos, take 1 g.notes))
  , check "pulling the lever raises it, and the lever stays down" (Open, Lever True, MkPos 1 0)
      (let g = step Interact (puzzleAt (MkPos 0 0) East)
       in (edgeIn g (MkPos 0 0) East, featureAt (currentLevel g) (MkPos 0 0), (step Forward g).pos))
  , check "pulling it back drops it again" (Gate, Lever False)
      (let g = step Interact (step Interact (puzzleAt (MkPos 0 0) East))
       in (edgeIn g (MkPos 0 0) East, featureAt (currentLevel g) (MkPos 0 0)))
  , check "the plates in order raise the portcullis they are wired to" (Gate, Open, [PlatesDone])
      (let g0 = step Interact (puzzleAt (MkPos 0 0) East)
           g = foldl (flip step) g0 [Forward, Forward, Forward]
       in (edgeIn g0 (MkPos 0 1) East, edgeIn g (MkPos 0 1) East, take 1 g.notes))
  , check "a plate out of order sends the pressed ones back up" (Plate 1 False, [PlatesReset])
      (let g0 = { floors $= updateAt 36 (setCell (MkPos 1 0) '5') } (puzzleAt (MkPos 2 0) East)
           g = step Forward g0
       in (featureAt (currentLevel g) (MkPos 1 0), take 1 g.notes))
  , check "walking back over a pressed plate changes nothing" (Plate 1 True, Plate 2 True)
      (let g0 = step Interact (puzzleAt (MkPos 0 0) East)
           g = foldl (flip step) g0 [Forward, Forward, TurnLeft, TurnLeft, Forward]
       in (featureAt (currentLevel g) (MkPos 1 0), featureAt (currentLevel g) (MkPos 2 0)))
  , check "the shutter floor drops the portcullis behind" (Gate, [ShutIn])
      (let g0 = { floors $= updateAt 36 (setGate True (MkPos 0 1) East) } (puzzleAt (MkPos 0 0) South)
           g = step Forward g0
       in (edgeIn g (MkPos 0 1) East, take 1 g.notes))
  , check "the cog door wants a cog" (MkPos 2 0, [CogDoorShut])
      (let g = step Forward (puzzleAt (MkPos 2 0) South) in (g.pos, take 1 g.notes))
  , check "with a cog it opens for good, and the cog is spent" (MkPos 2 1, Door, False)
      (let g = step Forward ({ inventory := [BrassCog] } (puzzleAt (MkPos 2 0) South))
       in (g.pos, edgeIn g (MkPos 2 0) South, elem BrassCog g.inventory))
  , check "facing the riddle door" (Just 0, Nothing)
      (facingRiddle (puzzleAt (MkPos 2 1) East), facingRiddle (puzzleAt (MkPos 2 1) West))
  , check "the right answer opens the riddle door" (Door, [RiddleSolved])
      (let g = step (Answer 1) (puzzleAt (MkPos 2 1) East) in (edgeIn g (MkPos 2 1) East, take 1 g.notes))
  , check "a wrong answer wakes an automaton, and the door stays to be tried again" ("Fighting", RiddleDoor, True)
      (let g = step (Answer 0) (puzzleAt (MkPos 2 1) East)
       in (isMode g, edgeIn g (MkPos 2 1) East, elem RiddleWrong g.notes))
  , check "the riddle menu answers and closes" (Just (Core (Answer 2)), NoMenu)
      (pick start (RiddleMenu 0) 2)
  , check "the brass cog is saved and cannot be sold" (Just [BrassCog], 0)
      (map (.inventory) (loadText dun (saveText ({ inventory := [BrassCog] } start))), sellPrice BrassCog)
  ]

successionTests : List Result
successionTests =
  [ check "the heir's abilities: three quarters of the way from the race's to the parent's" (MkAbilities 15 9 8 15 12 12)
      (heirAbilities ({ abilities := MkAbilities 18 10 10 18 14 14 } (recruit "a" Fighter)))
  , check "an heir always qualifies for the parent's class" True
      (all (\k => qualifies k (heirAbilities ({ abilities := requirement k } (recruit "a" k)))) allClasses)
  , check "an old member retires and the heir takes the place" (Just ("ガイ", 1, 216, Female), [Retired "アルド" "ガイ"])
      (let g = step (Retire 0 "ガイ" Female Fighter) (oldAtTavern 55)
       in (map (\c => (c.name, c.level, c.age, c.sex)) (memberAt 0 g.party), take 1 g.notes))
  , check "the retiring member's gear goes to the inventory" [Gear Mace]
      (let g = step (Retire 0 "ガイ" Male Fighter) ({ party $= updateAt 0 ({ wielded := Just Mace }) } (oldAtTavern 55))
       in filter (== Gear Mace) g.inventory)
  , check "too young to retire" [NotOldEnough "アルド"] (take 1 (step (Retire 0 "ガイ" Male Fighter) (oldAtTavern 30)).notes)
  , check "the heir keeps the spells up to the third step" (Just [Heal, Prayer, Cure, DeepHeal, Bless])
      (let g = step (Retire 2 "ガイ" Male Priest) ({ party $= updateAt 2 ({ age := 12 * 55, level := 13 }) } tavern)
       in map (.learned) (memberAt 2 g.party))
      -- a priest's heir, a priest again
  , check "the retire menu: only the old, then class, sex and name" (RetireWho, HeirClass 0, HeirSex 0 Fighter, HeirName 0 Fighter Male "")
      (snd (pick (oldAtTavern 30) RetireWho 0), snd (pick (oldAtTavern 55) RetireWho 0),
       snd (pick (oldAtTavern 55) (HeirClass 0) 0), snd (pick (oldAtTavern 55) (HeirSex 0 Fighter) 0))
  , check "the youth potion: five years younger, not below the start" (Just 540, Just 216)
      (map (.age) (memberAt 0 (step (UseOn YouthPotion 0) ({ inventory := [YouthPotion], party $= updateAt 0 ({ age := 600 }) } start)).party),
       map (.age) (memberAt 0 (step (UseOn YouthPotion 0) ({ inventory := [YouthPotion], party $= updateAt 0 ({ age := 250 }) } start)).party))
  , check "a youth potion is not wasted on the young" [NoNeed] (take 1 (step (UseOn YouthPotion 0) ({ inventory := [YouthPotion] } start)).notes)
  , check "Selene sells the youth potion" True (elem YouthPotion (shopStock Selene))
  , check "the spring of youth: ten years for a level" (Just (480, 4))
      (map (\c => (c.age, c.level)) (memberAt 0 (step (DrinkYouth 0)
         ({ party $= updateAt 0 ({ age := 600, level := 5, xp := 600 }) } (onFloor 37 (MkPos 0 8) North))).party))
  , check "level 1 has nothing to give the spring" [NoLevelToGive "アルド"]
      (take 1 (step (DrinkYouth 0) (onFloor 37 (MkPos 0 8) North)).notes)
  , check "the youth potion is saved" (Just [YouthPotion])
      (map (.inventory) (loadText dun (saveText ({ inventory := [YouthPotion] } start))))
  ]

ageTests : List Result
ageTests =
  [ check "a night in camp is a month older" (Just 217) (map (.age) (memberAt 0 (step Bivouac start).party))
  , check "a night at the inn is a month older" (Just 217) (map (.age) (memberAt 0 (step (Lodge Stables) ({ gold := 100 } inn)).party))
  , check "a level is half a year older" 222
      (let (c, _, _) = ageBy 6 (recruit "a" Fighter) (fromSeed 1) in c.age)
  , check "a level from experience is half a year older" (2, 222)
      (let (c, _, _) = gainXp 100 (recruit "a" Fighter) (fromSeed 1) in (c.level, c.age))
  , check "one who dies of age after the last battle ends the game" True
      (all (\s => let g' = foldl (flip step) (battleWith s (const [{ age := 12 * 75 + 6, xp := 99 } (recruit "a" Fighter)]) [MkGroup Slime [1] []])
                                  [Give (Fight 0), Give (Fight 0), Give (Fight 0)]
                   in case g'.mode of
                        Exploring => any alive g'.party
                        _ => True) seeds)
  , check "restarting makes everyone young again, even the ones old age took" (Just (216, False, Female))
      (let g = step Restart ({ mode := Defeated, party $= updateAt 1 ({ hp := 0, age := 900, expired := True }) } start)
       in map (\c => (c.age, c.expired, c.sex)) (memberAt 1 g.party))
  , check "the dead do not grow older" 216
      (let (c, _, _) = ageBy 120 ({ hp := 0 } (recruit "a" Fighter)) (fromSeed 1) in c.age)
  , check "no toll before old age" True
      (all (\s => let (_, ns, _) = ageBy 12 ({ age := 12 * 40 } (recruit "a" Fighter)) (fromSeed s) in null ns) seeds)
  , check "past old age the abilities may wither" True
      (any (\s => let (_, ns, _) = ageBy 12 ({ age := 12 * 55 } (recruit "a" Fighter)) (fromSeed s)
                  in any (\n => case n of
                                  Withered _ _ => True
                                  _ => False) ns) seeds)
  , check "past the lifespan old age may take a member for good" True
      (any (\s => let (c, _, _) = ageBy 12 ({ age := 12 * 75 } (recruit "a" Fighter)) (fromSeed s)
                  in c.expired && not (alive c)) seeds)
  , check "an elf lives long" True
      (all (\s => let (c, ns, _) = ageBy 12 ({ age := 12 * 75 } (recruitAs "a" Elf (raceBase Elf) Fighter)) (fromSeed s)
                  in alive c && null ns) seeds)
  , check "the temple cannot bring back one taken by old age" ([GoneForGood "アルド"], 1000)
      (let g' = step (Care 0) ({ gold := 1000, party $= updateAt 0 ({ hp := 0, expired := True }) } chapel)
       in (take 1 g'.notes, g'.gold))
  , check "the room of time: a year for everyone" (Just 228, True)
      (let g = step Forward (onFloor 37 (MkPos 6 3) North)
       in (map (.age) (memberAt 0 g.party), elem TimeFlows g.notes))
  , check "the time wraith's touch ages" True
      (any (\s => any (\n => case n of
                               AgedByTouch _ => True
                               _ => False) (roundNotes (foesOnly [MkGroup TimeWraith [99, 99, 99] []] s))) seeds)
  , check "the young's door in the Spring" (MkPos 12 0, MkPos 12 1)
      ((step Forward (onFloor 37 (MkPos 12 1) North)).pos,
       (step Forward ({ party $= map ({ age := 12 * 60 }) } (onFloor 37 (MkPos 12 1) North))).pos)
  , check "the warp under the spring of youth leads out past the elder's door" (37, MkPos 4 8)
      (let g = step Forward (onFloor 37 (MkPos 0 8) South) in (g.floor, g.pos))
  , check "the elder's door lets the old through" (True, False)
      (admits Elder [{ age := 12 * 50 } (recruit "a" Fighter)], admits Young [{ age := 12 * 50 } (recruit "a" Fighter)])
  ]

townsTests : List Result
townsTests =
  [ check "Garm turns away a party with women" (worldMap, [GateBarred Garm])
      (let g = step Interact (outsideOf garmMap) in (g.floor, take 1 g.notes))
  , check "Garm lets in a party of men" garmMap ((step Interact (allOf Male (outsideOf garmMap))).floor)
  , check "Selene lets in a party of women, not of men" (seleneMap, worldMap)
      ((step Interact (allOf Female (outsideOf seleneMap))).floor, (step Interact (allOf Male (outsideOf seleneMap))).floor)
  , check "the fountain turns a man into a woman and back" (Just Female, Just Male, [Bathed "アルド" Female])
      (let g1 = step (Bathe 0) (onFloor 36 (MkPos 4 6) North)
           g2 = step (Bathe 0) g1
       in (map (.sex) (memberAt 0 g1.party), map (.sex) (memberAt 0 g2.party), take 1 g1.notes))
  , check "no fountain, no change" (Just Male) (map (.sex) (memberAt 0 (step (Bathe 0) (onFloor 36 (MkPos 3 6) North)).party))
  , check "the women's door stops men and lets women through" ((MkPos 4 10, [BarredDoor Women]), MkPos 5 10)
      (let g = step Forward (allOf Male (onFloor 36 (MkPos 4 10) East))
       in ((g.pos, take 1 g.notes), (step Forward (allOf Female (onFloor 36 (MkPos 4 10) East))).pos))
  , check "the Spring leads up into Selene" seleneMap
      ((step Interact (allOf Female (onFloor 37 (MkPos 0 0) North))).floor)
  , check "men from the Spring are stopped at Selene" 37
      ((step Interact (allOf Male (onFloor 37 (MkPos 0 0) North))).floor)
  , check "a woman who joined in Garm cannot go down into the Spring" (garmMap, [BarredDoor Men])
      (let g = step Interact (doorIn garmMap garmRows 'D') in (g.floor, take 1 g.notes))
  , check "a party of men goes down from Garm into the Spring" 36
      ((step Interact (allOf Male (doorIn garmMap garmRows 'D'))).floor)
  , check "B2 has a fountain too, by the men's door" SexFountain (featureOn 37 (MkPos 5 6))
  , check "Garm's shop sells the katana" True (elem (Gear Katana) (shopStock Garm))
  , check "the deliveries between the two towns" (Just Selene, Just Garm) (deliverTo WineToSelene, deliverTo SilkToGarm)
  , check "the Spring's cells" (SexFountain, YouthSpring, TimeRoom)
      (featureOn 36 (MkPos 4 6), featureOn 37 (MkPos 0 8), featureOn 37 (MkPos 6 2))
  , check "the barred doors pass by sex and by age" (True, False, True, False)
      (admits Men [recruit "a" Fighter], admits Women [recruit "a" Fighter],
       admits Young [recruit "a" Fighter], admits Elder [recruit "a" Fighter])
  ]

genderTests : List Result
genderTests =
  [ check "the starting party: three men, three women" [Male, Female, Male, Female, Female, Male] (map (.sex) start.party)
  , check "the tavern makes a woman" (Just (Female, 480))
      (map (\c => (c.sex, c.age)) (head' (step (Recruit Female "リナ" Elf (MkAbilities 7 14 10 6 9 6) Mage) tavern).roster))
  , check "a new member starts at the race's age" [18, 40, 30, 30, 20]
      (map (\r => years (recruitAs "a" r (raceBase r) Fighter)) allRaces)
  , check "sex, age and old age are saved" (Just (Female, 300, True))
      (loadText dun (saveText ({ party $= updateAt 0 ({ sex := Female, age := 300, expired := True }) } start))
         >>= \g => map (\c => (c.sex, c.age, c.expired)) (memberAt 0 g.party))
  , check "a version 11 save is read as men of their race's age" (Just [(Male, 216), (Male, 216)])
      (let v11 = unlines (map (\l => if isPrefixOf "lambda-crawl save" l then "lambda-crawl save 11"
                                     else if isPrefixOf "member " l then joinBy "|" (take 17 (forget (split (== '|') l))) else l)
                             (lines (saveText start)))
       in map (map (\c => (c.sex, c.age)) . take 2 . (.party)) (loadText dun v11))
  , check "the sex comes after the class" (Nothing, NameEntry Human (standard Thief) Thief Female "")
      (pick start (SexMenu Human (standard Thief) Thief) 1)
  ]

trickTests : List Result
trickTests =
  [ check "every warp and chute stands on its trick" True
      (all (\((f, p), _) => elem (featureOn f p) [Warp, Chute]) dun.warps)
  , check "the castle warp carries the party" (29, MkPos 12 0, True)
      (let g = step Forward (onFloor 29 (MkPos 3 6) West) in (g.floor, g.pos, elem Warped g.notes))
  , check "a chute drops to the floor below" (32, MkPos 9 4, True)
      (let g = step Forward (onFloor 31 (MkPos 8 4) East) in (g.floor, g.pos, elem FellThrough g.notes))
  , check "a spinner turns the party around" True
      (any (\s => (step Forward ({ rng := fromSeed s } (onFloor 25 (MkPos 7 5) East))).facing /= East) seeds)
  , check "the dark is not mapped" (MkPos 4 7, False, True, True)
      (let g = step Forward (onFloor 25 (MkPos 4 8) North)
       in (g.pos, elem (25, MkPos 4 7) g.visited, inDarkness g, elem InDarkness g.notes))
  , check "the map scroll shows the whole floor" (True, [])
      (let g = step ReadMap ({ inventory := [MapScroll] } (onFloor 25 (MkPos 4 8) North))
       in (length g.visited > 50, g.inventory))
  , check "the clairvoyance shows the whole floor" (True, Just 6)
      (let g = step (CastOutside 5 Clairvoyance Nothing)
                 ({ party $= updateAt 5 ({ cls := Mage, level := 5, sp := 9, maxHp := 30, hp := 30 }) } (onFloor 25 (MkPos 4 8) North))
       in (length g.visited > 50, map (.sp) (memberAt 5 g.party)))
  , check "Linden sells the map scroll" True (elem MapScroll (shopStock Linden))
  , check "no tricks outside the frost keep, the castle and the volcano, but the Spring's way out" [37]
      (filter (\f => length (cellsOf [Spinner, Warp, Chute, Dark] f) > 0)
              (filter (\f => f < 25 || f > 33) [0 .. length dun.floors `minus` 1]))
  , check "every warp and chute leads somewhere" True
      (all (\f => all (\p => isJust (lookup (f, p) dun.warps)) (cellsOf [Warp, Chute] f)) ([25 .. 33] ++ [37]))
  , check "unknown gear lies only in the far dungeons" True
      (all (\(f, _, c) => case c.loot of
                            Found (Unknown _) => case placeOf dun f of
                                                   Depth FrostKeep _ => True
                                                   Depth Castle _ => True
                                                   Depth Volcano _ => True
                                                   _ => False
                            _ => True) dun.chests)
  ]

ailmentTests : List Result
ailmentTests =
  [ check "a sleeper takes no order but the party is not lost" (False, True, [0, 1, 2, 3, 4])
      (let p = updateAt 5 ({ asleep := True }) start.party
       in (maybe True orderable (memberAt 5 p), maybe False canAct (memberAt 5 p), orderIndices p))
  , check "a statue is out of the fight" (False, False)
      (let c = { stoned := True } (plainCharacter "a" Fighter 3 10 10 0 0) in (canAct c, present c))
  , check "a party of statues is wiped out" Lost
      (let (_, _, _, _, o) = fightRound (map ({ stoned := True }) start.party) (MkBattle [MkGroup Slime [5] []] [] 1 [] noBoons) (fromSeed 1) in o)
  , check "the wraith drains a level" True
      (let p = map ({ level := 5, xp := 600, maxHp := 40, hp := 40 }) start.party
       in any (\s => let (_, _, _, ns, _) = fightRound p (MkBattle [MkGroup Wraith [20, 20, 20] []] (replicate 6 Parry) 1 [] noBoons) (fromSeed s)
                     in any (\n => case n of
                                     Drained _ 4 => True
                                     _ => False) ns) seeds)
  , check "a drained level takes its experience and HP" (4, 300, True)
      (let c = drain (plainCharacter "a" Fighter 5 40 40 0 600) in (c.level, c.xp, c.maxHp < 40))
  , check "level 1 has nothing to lose" (1, 0)
      (let c = drain (plainCharacter "a" Fighter 1 10 10 0 0) in (c.level, c.xp))
  , check "a drained level 2 falls to 0 experience" (1, 0)
      (let c = drain (plainCharacter "a" Fighter 2 20 20 0 100) in (c.level, c.xp))
  , check "a bat's bite may put a member to sleep" True
      (any (\s => any (\n => case n of
                               FellAsleep _ => True
                               _ => False) (roundNotes (foesOnly [MkGroup Bat [20, 20, 20] []] s))) seeds)
  , check "the golem's gaze turns a member to stone" True
      (any (\s => let (p, _, _, _, _) = foesOnly [MkGroup Golem [99, 99] []] s in any (.stoned) p) seeds)
  , check "the yeti breathes frost" True
      (any (\s => any (\n => case n of
                               ColdBreath _ => True
                               _ => False) (roundNotes (foesOnly [MkGroup Yeti [99, 99] []] s))) seeds)
  , check "the death knight swings a deadly blow" True
      (any (\s => any (\n => case n of
                               DeadlyBlow _ => True
                               _ => False) (roundNotes (foesOnly [MkGroup DeathKnight [99] []] s))) seeds)
  , check "a dark mage silences or lulls" (True, True)
      (let ns = concatMap (\s => roundNotes (foesOnly [MkGroup DarkMage [99, 99, 99] []] s)) seeds
       in (any (\n => case n of
                        Silenced _ => True
                        _ => False) ns,
           any (\n => case n of
                        SleepMist _ => True
                        _ => False) ns))
  , check "a silenced caster cannot be ordered to cast" False
      (canOrder (updateAt 5 ({ silenced := True }) start.party) 5 (Cast FireBolt (Just 0)))
  , check "sleep and silence end with the battle" (True, True)
      (let after = \s => foldl (flip step) (battleWith s (updateAt 4 ({ silenced := True }) . updateAt 5 ({ asleep := True })) [MkGroup Slime [1] []])
                                 [Give (Fight 0), Give (Fight 0), Give (Fight 0), Give Parry, Give Parry]
           ended = filter (\g => case g.mode of
                                   Fighting _ => False
                                   _ => True) (map after seeds)
       in (not (null ended), all (\g => all (\c => not c.asleep && not c.silenced) g.party) ended))
  , check "a party all asleep is not stuck" True
      (all (\s => let g' = step (Give (Fight 0)) (battleWith s (updateAt 0 ({ asleep := False }) . map ({ asleep := True })) [MkGroup Slime [5] []])
                   in case g'.mode of
                        Fighting b => isJust (chooser g'.party b)
                        _ => True) seeds)
  , check "the gold needle and the stone cure" (False, False)
      (let g = { party $= updateAt 1 ({ stoned := True }) . updateAt 2 ({ stoned := True }), inventory := [GoldNeedle] } start
           g1 = step (UseOn GoldNeedle 1) g
           g2 = step (CastOutside 4 StoneCure (Just 2)) ({ party $= updateAt 4 ({ level := 5, sp := 9 }) } g1)
       in (maybe True (.stoned) (memberAt 1 g1.party), maybe True (.stoned) (memberAt 2 g2.party)))
  , check "the temple turns stone back for 300 G" (Just False, 0)
      (let g' = step (Care 0) ({ gold := 300, party $= updateAt 0 ({ stoned := True, poisoned := True }) } (atDoorOf 't'))
       in (map (.stoned) (memberAt 0 g'.party), g'.gold))
  , check "a statue is not healed at the inn" (Just 3)
      (map (.hp) (memberAt 0 (map (restFor 4 True) (updateAt 0 ({ stoned := True, hp := 3 }) start.party))))
  , check "stone is saved" (Just True)
      (loadText dun (saveText ({ party $= updateAt 0 ({ stoned := True }) } start)) >>= \g => map (.stoned) (memberAt 0 g.party))
  , check "a statue leaves the front row" [0, 2, 3]
      (frontRow (updateAt 1 ({ stoned := True }) start.party))
  , check "the gold needle works in battle" (Just False)
      (let p = updateAt 1 ({ stoned := True }) start.party
           (p', _, _, _, _, _) = fightRoundWith [GoldNeedle] p (MkBattle [MkGroup Slime [99] []] (UseItem GoldNeedle (Just 1) :: replicate 4 Parry) 1 [] noBoons) (fromSeed 1)
       in map (.stoned) (memberAt 1 p'))
  , check "a statue cannot drink an elixir" [NoNeed]
      ((step (UseOn Elixir 0) ({ inventory := [Elixir], party $= updateAt 0 ({ stoned := True, hp := 3 }) } start)).notes)
  , check "Mare and Karst sell the gold needle" True
      (elem GoldNeedle (shopStock Mare) && elem GoldNeedle (shopStock Karst) && not (elem GoldNeedle (shopStock Linden)))
  ]


main : IO ()
main = do
  goldens <- sequence
    [ goldenWith "start-north" (MkPos 0 8) North Nothing
    , goldenWith "start-east" (MkPos 0 8) East Nothing
    , goldenWith "door-east" (MkPos 2 2) East Nothing 
    , goldenWith "door-through-left-opening" (MkPos 2 3) East Nothing 
    , goldenWith "battle-slime" (MkPos 0 8) North (Just (sprite Slime)) 
    , goldenOn (floorAt 1) "lock-b2" (MkPos 0 6) South Nothing 
    , goldenOn testWorld "out-forest" (MkPos 2 4) North Nothing
    , goldenOn testWorld "out-water" (MkPos 6 4) North Nothing
    , goldenOn testWorld "out-meadow-horizon" (MkPos 4 5) North Nothing
    , goldenOn testWorld "out-desert" (MkPos 5 6) East Nothing
    , goldenOn testWorld "out-hedge" (MkPos 1 4) South Nothing ]
  let results = clockTests ++ denTests ++ raidTests ++ casinoTests ++ manorTests ++ puzzleTests ++ successionTests ++ ageTests ++ townsTests ++ genderTests ++ trickTests ++ ailmentTests ++ appraiseTests ++ eliteTests ++ levelTests ++ dungeonTests ++ exploreTests ++ gearTests ++ spellTests ++ menuTests ++ configTests ++ tavernTests ++ campTests ++ deepTests ++ raceTests ++ storyTests ++ worldTownTests ++ depthTests ++ deliveryTests ++ itemTests ++ boonTests ++ saveTests ++ rngTests ++ partyTests ++ layoutTests ++ moveTests ++ battleTests ++ groupTests ++ statusTests ++ viewTests ++ worldTests ++ linkTests ++ goldens
      failed = filter (not . ok) results
  for_ failed $ \r => putStrLn ("FAIL " ++ r.name ++ ": " ++ r.detail)
  putStrLn (show (length results `minus` length failed) ++ "/" ++ show (length results) ++ " passed")
  if null failed then exitSuccess else exitFailure

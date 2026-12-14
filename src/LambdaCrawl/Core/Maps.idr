||| The hand-made world: the outside, the Old Labyrinth (five floors) and
||| the Sand Temple (two floors), with the contents of their chests.
|||
||| Inside a dungeon, the down stairs of a floor and the up stairs of the
||| floor below are at the same cell; the up stairs of the first floor lead
||| out to the entrance on the world map.
module LambdaCrawl.Core.Maps

import Data.List
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.World

%default total

||| The first floor: 10 x 9 cells.  The party starts at the entrance in
||| the bottom-left corner, facing north.
public export
floor1 : List String
floor1 =
  [ "+-+-+-+-+-+-+-+-+-+-+"
  , "|. . . . .|. . . . >|"
  , "+ +-+-+-+ + +-+-+-+ +"
  , "|.|. . .|.|.|. . .|.|"
  , "+ + +-+ + + + +-+ + +"
  , "|.|.|.D$|. . .|.|.|.|"
  , "+ + + +-+-+-+-+ + + +"
  , "|. .|. . . . . .|. .|"
  , "+-+ +-+-+D+-+-+ +-+ +"
  , "|. . . .|.|. . . .|.|"
  , "+ +-+-+ + + +-+-+ + +"
  , "|.|. .|. .|.|. .D$|.|"
  , "+ + + +-+-+ + + +-+ +"
  , "|. .|. . . .|.|. . .|"
  , "+-+-+-+ +-+-+ +-+-+-+"
  , "|. . . . .D. . ^ . .|"
  , "+ +-+-+-+-+-+-+-+-+ +"
  , "|< . . . . . . . . .|"
  , "+-+-+-+-+-+-+-+-+-+-+"
  ]

||| The second floor: a locked door guards the way down.
public export
floor2 : List String
floor2 =
  [ "+-+-+-+-+-+-+-+-+-+-+"
  , "|. . .|. . . . . . <|"
  , "+ +-+-+ +-+-+-+-+-+ +"
  , "|.|. . .|. . . . .|.|"
  , "+ + +-+-+D+-+-+ +-+ +"
  , "|. .|. . $ . .|. . .|"
  , "+-+ + +-+-+-+ +-+ +-+"
  , "|. .|. .|. . . .|. .|"
  , "+ +-+ + +-+-+-+-+ + +"
  , "|. . .|. . . . . .|.|"
  , "+-+-+ +-+-+ +-+-+-+ +"
  , "|. . . ^ .|. . . . $|"
  , "+ +-+-+-+ +-+-+ +-+-+"
  , "|.|. . .|. .|. . . .|"
  , "+ + +-+ +-+ +-+-+-+ +"
  , "|.|. .|. .|. . . . .|"
  , "+L+-+ +-+ +-+-+-+ +-+"
  , "|.|. . . . .|. . . .|"
  , "+ +-+-+ +-+ +-+ +-+-+"
  , "|>|. . . .|. $ . . .|"
  , "+-+-+-+-+-+-+-+-+-+-+"
  ]

||| The third floor: the orb waits behind a door in the far corner.
public export
floor3 : List String
floor3 =
  [ "+-+-+-+-+-+-+-+-+-+-+"
  , "|$ . . .|> . . . .D$|"
  , "+ +-+-+ +-+-+-+ +-+-+"
  , "|.|. . . .|. . .|. .|"
  , "+ + +-+-+ +-+ + +-+ +"
  , "|.|. .|. . .|.|. . .|"
  , "+ +-+ +-+-+ + +-+-+ +"
  , "|. . .|. .|. . . .|.|"
  , "+-+ +-+ + +-+-+ + + +"
  , "|. .|. .|. . .|. .|.|"
  , "+ + +-+ +-+ + +-+ + +"
  , "|.|. . . .|. .|. . .|"
  , "+ +-+-+ +-+ +-+-+-+ +"
  , "|. . .|. ^ . . . .|.|"
  , "+-+ + +-+-+-+-+ + + +"
  , "|. .|. . . .|. .|. .|"
  , "+ +-+ +-+-+ +-+ +-+ +"
  , "|. . .|. . . .|. . .|"
  , "+ +-+-+-+-+ +-+-+-+ +"
  , "|< . . . . ^ . . . $|"
  , "+-+-+-+-+-+-+-+-+-+-+"
  ]

||| The fourth floor: the way down is sealed; only the orb opens it.
public export
floor4 : List String
floor4 =
  [ "+-+-+-+-+-+-+-+-+-+-+"
  , "|$ . . .|< . . . . .|"
  , "+ +-+-+ + +-+-+-+-+ +"
  , "|. ^ $|. . . . .|. .|"
  , "+-+-+ +-+-+-+-+ + + +"
  , "|. . . . . .|. .|.|.|"
  , "+ +-+-+ +-+ + +-+ + +"
  , "|.|. .|. .|. . . .|.|"
  , "+ + + + + +-+-+-+ + +"
  , "|.|.|$|. .|. ^ . .|.|"
  , "+ + +D+-+-+-+-+ +-+ +"
  , "|. .|. . . . .|. . .|"
  , "+-+ +-+ +-+-+ +-+-+ +"
  , "|. . .|. . .|. . .|.|"
  , "+ +-+ +-+ + +-+-+ + +"
  , "|.|>S. . .|. . . . .|"
  , "+ +-+-+-+-+-+ +-+-+ +"
  , "|. . . ^ . . . .|. .|"
  , "+ +-+-+-+-+-+-+ + + +"
  , "|. . . . . . . . .|$|"
  , "+-+-+-+-+-+-+-+-+-+-+"
  ]

||| The fifth floor: the dragon's lair `W` is the only way into the vault.
public export
floor5 : List String
floor5 =
  [ "+-+-+-+-+-+-+-+-+-+-+"
  , "|. . . . . . .|. . $|"
  , "+ +-+-+-+-+-+ + + + +"
  , "|.|. . . . .|.|. . .|"
  , "+ + +-+-+-+ + + + + +"
  , "|.|.|. ^ .|.|.|. . .|"
  , "+ + + +-+ + + + + + +"
  , "|. .|.|$|.|. .|. . .|"
  , "+-+ + +D+ +-+ + + + +"
  , "|. .|. . . . . W . .|"
  , "+ +-+-+-+-+-+ + + + +"
  , "|. . . . ^ .|.|. . .|"
  , "+-+-+-+-+ + + + + + +"
  , "|. . . .|.|. .|. . .|"
  , "+ +-+-+ + +-+ + + + +"
  , "|.|< . .|. . .|. . .|"
  , "+ +-+-+-+-+-+ + + + +"
  , "|. . . . . . .|. . .|"
  , "+ +-+-+-+-+ + + + + +"
  , "|. . . . . .|.|. . $|"
  , "+-+-+-+-+-+-+-+-+-+-+"
  ]

public export
chestTable : List (Nat, Pos, ChestSpec)
chestTable =
  [ (0, MkPos 3 2, MkChest (Found IronKey) False)
  , (0, MkPos 8 5, MkChest (Gold 30) True)
  , (1, MkPos 4 2, MkChest (Gold 60) False)
  , (1, MkPos 6 9, MkChest (Found Potion) True)
  , (2, MkPos 0 0, MkChest (Found Potion) False)
  , (1, MkPos 9 5, MkChest (Found (Gear Cloak)) True)
  , (2, MkPos 9 0, MkChest (Found Orb) True)
  , (2, MkPos 9 9, MkChest (Found (Gear Sword)) False)
  , (7, MkPos 0 0, MkChest (Found Potion) False)
  , (7, MkPos 2 1, MkChest (Gold 150) True)
  , (7, MkPos 2 4, MkChest (Found (Gear FlameSword)) True)
  , (7, MkPos 9 9, MkChest (Found Antidote) False)
  , (8, MkPos 3 3, MkChest (Found Potion) True)
  , (8, MkPos 9 0, MkChest (Found (Gear Mithril)) False)
  , (8, MkPos 9 9, MkChest (Found (Gear HolyMace)) False)
  ]


||| The outside world; see `Core.World` for the characters.
export
world : List String
world =
  [ "MMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMM"
  , "MwwPPPMPPPPwwwMPwwwwPwPwwwPwwwPPPPwwPwwwwwwPwPwwwwPwwwwwPwwMMwwwwwwPMwMPwM"
  , "MwPMPPPMMPwwwwPPwMwwwwwwwwwwwPPPwwwPPPwwwwwPwwwwwwwwwPwwMwwPMMwPwwwPwwwwwM"
  , "MwPPPPPPPwwMwwPPMMPwwwwwwMwwwPwPwwwwPwwPwPwwwwwwwPwwPPwwwPwwPwwwwwwwPwwwwM"
  , "MwwPMMwwMMPwMwPMwMMwwwwwwwwPwwwwwwwwwwwPwwPwwwPwwPPwwwwMwPwwwMMPPwwwwwPPwM"
  , "MwMwwMwwwwPwMwwwwwwwMwMwwwwMwPUPwwPMwwwwwwwwwwwwwwwwwwwMwwwPwwwwPwMwwwwMwM"
  , "MwwwMwwwMwPwPwPwMwMwwwwPwwwwwP#wwPPwPwPwwwwPPwwwPwwwwwwPwwwPwMwwwwPwwwwwMM"
  , "MwwPMwwwMwwwwwwwwwMMPwPwwwPwww#MwPwwwwPwwwwwPwwwwPwwwPwwwwPPwPwwwwwwwwwPPM"
  , "MwwwwwwwwwwwwwPwPwMwwwPPwPPwPw#PwwwPwwwwwPwwwPwwwPwwwwwMw~PwwwMwPwwMwwPwPM"
  , "MwwwwMwwwMPwwwPwwwwwwwww#######wwwwwwwwwwMPwwwwwwwwwwwwMP~MwwwwwwwwMwwwwwM"
  , "MwwwwPwwwwPwwwPPwwMwwwww#wwwwwwwwwwwwwwPwwwwwPPwwwPwwwPMw~PwwwwwPwwwwwMwwM"
  , "MPwMwwMMwwMPwMPPPwwPwPww#wwPwPwwwMwMPwwwwwwwwMPMwwPwMwwww~PwwwPwPwwwwwwwwM"
  , "MwMwMwwMMMMPMMPMMMMMMMMw#MMMMMMMMPMPMwMMMMwwMMMMwPMMMMMMMMMMMwMMP~MwMMPMMM"
  , "M,,,,T,T,,,T,TT,TTTTTTTT,TTTT~~~~~~~~..........T.T.......~..T..~~~~~.....M"
  , "MTT,TT,,,T,,,,T,TTTT,,,T,,1TT~=====~~...............~....~....~~~~~~~...TM"
  , "M,,,T,T,,T,T,T,,T,,T,T,T,TTTT~=~~~=~~...........~~~~~~~~~....~~~~~~~~~h..M"
  , "MTT,,,TTT,,,TT,TT,,T,T,,,T,,T~=~~~===.........~~~~~~~~~~~~~...~~~~~~~.TT.M"
  , "MTT,T,,,TT,TTT,,,,,T,TTT,,,T,~=~~~~~=.........~~~~~~~~~~~~~T...~~~~~.....M"
  , "MTT,T,,TT,TTTT,T,,TT,,,,,T,,,~=====~=...###Q.~~~~~~~~~~~~~~~.....~....hT.M"
  , "M,,,,,,,,,,,T,,,TTTTTTTT,TTT.~=~~~~~=...#..#..~~~~~~~~~~~~~T...........h.M"
  , "M,,T,,T,,,TTT,,,,,,h.....,.....=.....####..#..~~~~~~~~~~~~~.....h........M"
  , "M,,T,,,,,,,,TT,,,TTh..H.....hh.............#....~~~~~~~~~................M"
  , "M,,T,,,,T,#########::::::..:::::::A::......#........~..h.......h.........M"
  , "M,T,,,,,,,#TT,,,,,,:AA:::A:::AA::2:A:......#T.................hT.........M"
  , "MTT,,T,,,,#,,,,,,,,::A:::::A:::::::::.T....####################.....T..h.M"
  , "Mmmmmmmmmm=~mmrmmmm:::::A:::::#:::::::A:::::::::::::::A.....M.#.........MM"
  , "Mmmmmmmrmm#mmmmmrmm::::A::::::#::::A:::::::A:::::::::A:M...T..#......M..MM"
  , "Mmmmm~mrrm#mmmmmmmm:::::::A:::#################:::A::A:.....M.#..........M"
  , "Mrrrmmmmmm#mrrmrmrm::A::::::::::::::::::::::::#::::A:::MMM...M#.MM.M.....M"
  , "M~mr~r~rmm#rmmmmmmr:::::::::::::A:A:A::::::::A#::::::::.MTM...#M........MM"
  , "Mmmmrm##=##rmmrmmrm:::::::::::::::::::::::::A:R:~AAA:::.MT.TMM#....MM....M"
  , "Mmmmmmmmrrmmmmrm~rm::::::A:::::::::::::A::::::=~~~~::::..T....#..MM......M"
  , "Mmmmmrmmmmmr~mrmmmr::A::::::::AA:::::::A::::A:#:~::::::....MM.#...MM.M...M"
  , "Mm~mm~mrmmmmmmmmrmm:::::A::A::::::A:::::::::AA#::::::::.MMT.M.#.M......MMM"
  , "Mm~rm~mr~mmmmmmmmmm:::::::::::::::::::::::::::###########T...M#....MM....M"
  , "Mmmmmm~~~~~mmmmmmmr:::::::A::AA:A::A::::::::A:::::A::::.#...M.#..........M"
  , "Mmrmm~~~~~~~mmmmmmm:::A::::A::A:::::::::::A::::::::::::.#..M..#T.M.M.MMM.M"
  , "Mm~mmr~~~~~mrmmmmmm::::A:::::::AAA:::M...........M.MMMM.#....T#..MT..MM..M"
  , "Mmm~mmmm~rrmrrmmmmrAAA::A:::::::A::::..M..M..M....M.....#MM.M.###.T......M"
  , "Mrmrmmrr~rrmmmmmm~rAA:::::::A::::::A:M..M..MMMMM.....MMT#MM..M..#..M..MMMM"
  , "M~mmmmmmmr~rmmmrmmr:::::::::A::::A:::M..M...M..M....MTM.#########........M"
  , "Mmmmmmmrmmrmmmmmmr~:::A::A:A::::A::AA...M...M..M.....M.M........#.......MM"
  , "MmmmmmmrmrmmmmmmmmmA::A::::A::::A::::...M.MMM........M..........V........M"
  , "Mmmmrmmmmmmmmm~mmmr::::AA:::::::::A::M...MTM.M..MM..M.M.M................M"
  , "Mmrmmmmmmrmmmm~mmmm::A::::A:A:A:AA:::.M.MTM.......MMM...MMM.M.......M....M"
  , "MmmmmmmmmmrmmmmmmmrAA::A:::::::A:::::MM.MTM.......M...M....MMM...M...M.MMM"
  , "Mmmm~mmrmmmrmmmmrm~::::AA::A:::::::::.MMTTMM.M..MMM............MMTTM.....M"
  , "Mrmmrrmm~r~mmmmrrmmA:::AAA:::A::::AA:..MMMMTM.M..M..M.MMM....MM..M..TMM..M"
  , "Mrrmmmmmmmrrrmrr~mrA:AAAA::::A:A:::::.MTTTTTM.....M..............M.......M"
  , "MMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMM"
  ]

||| The Sand Temple, first floor; `<` leads out to the desert.
export
temple1 : List String
temple1 =
  [ "+-+-+-+-+-+-+"
  , "|. . .|. . >|"
  , "+ +-+ + +-+ +"
  , "|. ^|. . .|.|"
  , "+ + +-+-+ + +"
  , "|.|. . .|. .|"
  , "+ +-+ + + +-+"
  , "|. . .|$|. .|"
  , "+-+ + + +-+ +"
  , "|. .|. . . .|"
  , "+ +-+-+-+ + +"
  , "|< . . . .|.|"
  , "+-+-+-+-+-+-+"
  ]

export
temple2 : List String
temple2 =
  [ "+-+-+-+-+-+-+"
  , "|. . . . .|<|"
  , "+ +-+-+-+ + +"
  , "|.|. . .|. .|"
  , "+ + +-+ + +-+"
  , "|.|.|$ .|. .|"
  , "+ + +-+ + + +"
  , "|. .|. . .|.|"
  , "+-+ + +-+ + +"
  , "|. . .|^ . .|"
  , "+ +-+-+ +-+ +"
  , "|$ . . . . .|"
  , "+-+-+-+-+-+-+"
  ]

||| The town: four streets of cobbles between the buildings.  Each door
||| is a nook in a wall; `E` is the gate out to the world.
export
townRows : List String
townRows =
  [ "BBBBBBBBBBBBBBBBBBBBB"
  , "BBBiBBBBBTTTBBBBsBBBB"
  , "B___________________B"
  , "B_BBBBB_hh_hh_BBBBB_B"
  , "B_BBBBB_______BBBBB_B"
  , "B_BBBBt_T~~~T_pBBBB_B"
  , "B_______T~~~T_______B"
  , "B_BBBB__T~~~T__BBBB_B"
  , "B_BBBB_________BBBB_B"
  , "B_BBBB__hh_hh__BBBB_B"
  , "B___________________B"
  , "BBBB_BBBBB_BBBBB_BBBB"
  , "BBBB_TTTTB_BTTTT_BBBB"
  , "BBBB_____________BBBB"
  , "BBBBBBBBBBEBBBBBBBBBB"
  ]

||| Mare, 21 by 15.
export
mareRows : List String
mareRows =
  [ "BBBBBBBBBBBBBBBBBBBBB"
  , "B~~~~~~~~~~~~~~~~~~~B"
  , "B~~=====~~~~~=====~~B"
  , "B~~=~~~=~~~~~=~~~=~~B"
  , "B~~~~~~=======~~~=~~B"
  , "BBBiBBB_______BBB_sBB"
  , "B___________________B"
  , "B_BBBB_BBBBBBB_BBBB_B"
  , "B_BBBt_B~~~~~B_pBBB_B"
  , "B______B~~~~~B______B"
  , "B_BBBB_BBB_BBB_BBBB_B"
  , "B___________________B"
  , "BTTTTBBBBB_BBBBBTTTTB"
  , "BBBBBBBBBB_BBBBBBBBBB"
  , "BBBBBBBBBBEBBBBBBBBBB"
  ]

||| Sahal, 21 by 15.
export
sahalRows : List String
sahalRows =
  [ "AAAAAAAAAAAAAAAAAAAAA"
  , "ABBBiBBBBA:ABBBBsBBBA"
  , "A::::::::::::::::::::"
  , "A:BBBB:T:~~~:T:BBBB:A"
  , "A:BBBt:::~~~:::pBBB:A"
  , "A::::::T:~~~:T::::::A"
  , "AA:BB::::::::::::BB:A"
  , "A:::BB:T:::::T:BB:::A"
  , "A:A::::::BBB::::::A:A"
  , "A:::BBB::B:B::BBB:::A"
  , "A:::::::::::::::::::A"
  , "AAA:BBBB::::BBBB:AAAA"
  , "AAA:::::::::::::::AAA"
  , "AAAAAAAAA:::AAAAAAAAA"
  , "AAAAAAAAAAEAAAAAAAAAA"
  ]

||| Nord, 21 by 15.
export
nordRows : List String
nordRows =
  [ "MMMMMMMMMMMMMMMMMMMMM"
  , "MPPBBBiBBBPPPBBBsBBPM"
  , "MP_________________PM"
  , "M__BBBB_PPPPP_BBBB__M"
  , "M__BBBt_______pBBB__M"
  , "M__BBBB__P_P__BBBB__M"
  , "M___________________M"
  , "MPP_BBBBB___BBBBB_PPM"
  , "MP__BBBBB___BBBBB__PM"
  , "M___________________M"
  , "M_PP__BBB___BBB__PP_M"
  , "M_PP__BBB___BBB__PP_M"
  , "M___________________M"
  , "MPPPPPPPP___PPPPPPPPM"
  , "MMMMMMMMMMEMMMMMMMMMM"
  ]

||| Karst, 21 by 15.
export
karstRows : List String
karstRows =
  [ "MMMMMMMMMMMMMMMMMMMMM"
  , "MMMMBBiBBMMMBBsBBMMMM"
  , "MMM__________________"
  , "MM__BBBBB_M_BBBBB__MM"
  , "MM__BBBBt_M_pBBBB__MM"
  , "M____________________"
  , "M_BBB__MMM_MMM__BBB_M"
  , "M_BBB__M_____M__BBB_M"
  , "M______M_____M______M"
  , "MM_____MMM_MMM_____MM"
  , "MMM_BBB_______BBB_MMM"
  , "MMM_BBB___M___BBB_MMM"
  , "MMMM______M______MMMM"
  , "MMMMMMMMM___MMMMMMMMM"
  , "MMMMMMMMMMEMMMMMMMMMM"
  ]

||| The numbers of the maps.
public export
labyrinthB1, worldMap, templeB1, townMap, labyrinthB4, labyrinthB5 : Nat
labyrinthB1 = 0
worldMap = 3
templeB1 = 4
townMap = 6
labyrinthB4 = 7
labyrinthB5 = 8

||| The maps of the towns after the first.
public export
mareMap, sahalMap, nordMap, karstMap : Nat
mareMap = 9
sahalMap = 10
nordMap = 11
karstMap = 12

export
templeChests : List (Nat, Pos, ChestSpec)
templeChests =
  [ (4, MkPos 3 3, MkChest (Gold 80) False)
  , (5, MkPos 2 2, MkChest (Found Potion) False)
  , (5, MkPos 0 5, MkChest (Found (Gear Cloak)) True)
  ]

||| Both ways of each link.
both : (Nat, Pos) -> (Nat, Pos) -> List ((Nat, Pos), (Nat, Pos))
both a b = [(a, b), (b, a)]

||| The stairs from map `f` down to map `f'`: each down stair of `f` with
||| the up stair on the same cell of `f'`.
stairs : List Level -> Nat -> Nat -> List ((Nat, Pos), (Nat, Pos))
stairs floors f f' =
  case (getAt f floors, getAt f' floors) of
    (Just upper, Just lower) =>
      concatMap (\p => if elem p (findAll UpStairs lower) then both (f, p) (f', p) else [])
                (findAll DownStairs upper)
    _ => []

||| The one cell of `c` on the world map.
worldCell : Char -> Either String Pos
worldCell c = case cellsOf c world of
  [p] => Right p
  _ => Left ("world: needs exactly one " ++ pack [c])

||| The one cell of `c` in the rows of a town.
cellIn : String -> List String -> Char -> Either String Pos
cellIn name rows c = case cellsOf c rows of
  [p] => Right p
  _ => Left (name ++ ": needs exactly one " ++ pack [c])

||| A town's gate and the doors of its inn, shop, temple and tavern.
townDoors : String -> Nat -> List String -> Either String ((Nat, Pos), List ((Nat, Pos), Facility))
townDoors name m rows = do
  gate <- cellIn name rows 'E'
  inn <- cellIn name rows 'i'
  shop <- cellIn name rows 's'
  chapel <- cellIn name rows 't'
  tavern <- cellIn name rows 'p'
  pure ((m, gate), [((m, inn), Inn), ((m, shop), Shop), ((m, chapel), Chapel), ((m, tavern), Tavern)])

||| The world's 18 by 12 regions, as (west, north, east, south), with
||| the monsters of each: the farther from Linden's region (the second
||| column of the second row), the stronger.
zonesOf : List (Nat, (Int, Int, Int, Int), List MonsterKind)
zonesOf =
  concatMap (\by => map (\bx => (worldMap, (1 + 18 * bx, 1 + 12 * by, 18 + 18 * bx, 12 + 12 * by), tier (dist bx by))) [0 .. 3]) [0 .. 3]
  where
    dist : Int -> Int -> Nat
    dist bx by = cast (abs (bx - 1) + abs (by - 1))
    tier : Nat -> List MonsterKind
    tier 0 = [Slime, GiantRat, Bat, Kobold]
    tier 1 = [Kobold, Skeleton, Bat, Zombie]
    tier 2 = [Skeleton, Zombie, Ogre, Wraith]
    tier _ = [Ogre, Wraith, Troll, Salamander]

||| The one up stair of a floor.
upStair : String -> Level -> Either String Pos
upStair name lv = case findAll UpStairs lv of
  [p] => Right p
  _ => Left (name ++ ": needs exactly one up stair")

export
dungeon : Either String Dungeon
dungeon = do
  f1 <- parseLevel "B1" floor1
  f2 <- parseLevel "B2" floor2
  f3 <- parseLevel "B3" floor3
  w <- parseWorld "world" world
  t1 <- map ({ look := Indoor SandstoneFloor SandstoneWall }) (parseLevel "T1" temple1)
  t2 <- map ({ look := Indoor SandstoneFloor SandstoneWall }) (parseLevel "T2" temple2)
  tw <- parseWorld "town" townRows
  mare <- parseWorld "Mare" mareRows
  sahal <- parseWorld "Sahal" sahalRows
  nord <- parseWorld "Nord" nordRows
  karst <- parseWorld "Karst" karstRows
  f4 <- parseLevel "B4" floor4
  f5 <- parseLevel "B5" floor5
  townGate <- worldCell 'H'
  (lindenGate, lindenDoors) <- townDoors "Linden" townMap townRows
  (mareGate, mareDoors) <- townDoors "Mare" mareMap mareRows
  (sahalGate, sahalDoors) <- townDoors "Sahal" sahalMap sahalRows
  (nordGate, nordDoors) <- townDoors "Nord" nordMap nordRows
  (karstGate, karstDoors) <- townDoors "Karst" karstMap karstRows
  mareCell <- worldCell 'Q'
  sahalCell <- worldCell 'R'
  nordCell <- worldCell 'U'
  karstCell <- worldCell 'V'
  gate1 <- worldCell '1'
  gate2 <- worldCell '2'
  in1 <- upStair "B1" f1
  in2 <- upStair "T1" t1
  let floors = [f1, f2, f3, w, t1, t2, tw, f4, f5, mare, sahal, nord, karst]
      gate = snd lindenGate
      links = both (worldMap, gate1) (labyrinthB1, in1) ++ both (worldMap, gate2) (templeB1, in2)
              ++ both (worldMap, townGate) lindenGate ++ both (worldMap, mareCell) mareGate
              ++ both (worldMap, sahalCell) sahalGate ++ both (worldMap, nordCell) nordGate
              ++ both (worldMap, karstCell) karstGate
              ++ stairs floors 0 1 ++ stairs floors 1 2 ++ stairs floors 2 labyrinthB4
              ++ stairs floors labyrinthB4 labyrinthB5 ++ stairs floors 4 5
      doors = lindenDoors ++ mareDoors ++ sahalDoors ++ nordDoors ++ karstDoors
  pure (MkDungeon floors (chestTable ++ templeChests) (townMap, gate, North) (townMap, gate) doors links
          [ Depth Labyrinth 0, Depth Labyrinth 1, Depth Labyrinth 2, Overworld, Depth Temple 0, Depth Temple 1, Town Linden
          , Depth Labyrinth 3, Depth Labyrinth 4, Town Mare, Town Sahal, Town Nord, Town Karst ]
          [ [Slime, GiantRat, Kobold, Skeleton]
          , [Kobold, Skeleton, Bat, Zombie]
          , [Skeleton, Bat, Zombie, Ogre]
          , [Slime, GiantRat, Bat, Kobold]
          , [Kobold, Skeleton, Bat, Zombie]
          , [Skeleton, Zombie, Ogre]
          , []
          , [Skeleton, Ogre, Wraith, Troll, Salamander]
          , [Wraith, Troll, Salamander, DarkMage]
          , [], [], [], [] ]
          [ ((townMap, MkPos 2 6), Elder), ((townMap, MkPos 18 6), Guard)
          , ((townMap, MkPos 7 2), Traveler), ((townMap, MkPos 13 10), Scholar)
          , ((mareMap, MkPos 10 4), Fisher), ((mareMap, MkPos 4 9), Sailor)
          , ((sahalMap, MkPos 10 7), Nomad), ((sahalMap, MkPos 5 10), Seer)
          , ((nordMap, MkPos 10 8), Hunter), ((nordMap, MkPos 2 9), Smith)
          , ((karstMap, MkPos 10 7), Miner), ((karstMap, MkPos 6 12), Hermit) ]
          [ ((0, MkPos 2 8), 0), ((1, MkPos 0 6), 1), ((2, MkPos 5 0), 2)
          , ((labyrinthB4, MkPos 3 7), 3), ((labyrinthB5, MkPos 6 4), 4), ((5, MkPos 2 1), 5) ]
          [ (worldMap, MkPos 20 16), (worldMap, MkPos 24 17), (worldMap, MkPos 30 20), (worldMap, MkPos 35 21) ]
          [ (Linden, lindenGate), (Mare, mareGate), (Sahal, sahalGate), (Nord, nordGate), (Karst, karstGate) ]
          zonesOf)

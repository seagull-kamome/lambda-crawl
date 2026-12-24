||| The hand-made world: the outside, the Old Labyrinth (five floors) and
||| the Sand Temple (two floors), with the contents of their chests.
|||
||| Inside a dungeon, the down stairs of a floor and the up stairs of the
||| floor below are at the same cell; the up stairs of the first floor lead
||| out to the entrance on the world map.
module LambdaCrawl.Core.Maps

import Data.List
import LambdaCrawl.Core.Depths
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
  , "MwwPMMwwMMPwMwPMwMMwwwwwwwwPwwwwwwwwwwwPwwPwwwPwwPPwwwwMwPwwwMMP4wwwwwPPwM"
  , "MwMwwMwwwwPwMwwwwwwwMwMwwwwMwPU##################################wMwYwwMwM"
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
  , "M,,T,,,,T,#########::::::..:::::::A::......#........~..h.......h..7......M"
  , "M,T,,,,,,,#TT,,,,,,:AA:::A:::AA::2:A:......#T.................hT.........M"
  , "MTT,,T,,,,#,,,,,,,,::A:::::A:::::::::.T....####################.....T..h.M"
  , "Mmmmmmmmmm=~mmrmmmm:::::A:::::#:::::::A:::::::::::::::A.....M.#.........MM"
  , "Mmmmmmmrmm#mmmmmrmm::::A::::::#::::A:::::::A:::::::::A:M...T..#......M..MM"
  , "Mmmmm~mrrm#mmmmmmmm:::::::A:::#################:::A::A:.....M.#..........M"
  , "Mrrrmmmmmm#mrrmrmrm::A::::::::::::::::::::::::#::::A:::MMM...M######5....M"
  , "M~mr~r~rmm#rmmmmmmr:::::::::::::A:A:A::::::::A#::::::::.MTM...#M........MM"
  , "Mmmmr3##=##rmmrmmrm:::::::::::::::::::::::::A:R:~AAA:::.MT.TMM#....MM....M"
  , "Mmmmmmmmrrmmmmrm~rm::::::A:::::::::::::A::::::=~~~~::::..T....#..MM......M"
  , "Mmmmmrmmmmmr~mrmmmr::A::::::::AA:::::::A::::A:#:~::::::....MM.#...MM.M...M"
  , "Mm~mm~mrmmmmmmmmrmm:::::A::A::::::A:::::::::AA#::::::::.MMT.M.#.M......MMM"
  , "Mm~rm~mr~mXmmmmmmmm:::::::::::::::::::::::::::###########T...M#....MM....M"
  , "Mmmmmm~~~~~mmmmmmmr:::::::A::AA:A::A::::::::A:::::#::::.#...M.#..........M"
  , "Mmrmm~~~~~~~mmmmmmm:::A::::A::A:::::::::::A:::::::#::::.#..M..#T.M.M.MMM.M"
  , "Mm~mmr~~~~~mrmmmmmm::::A:::::::AAA:::M...........M#MMMM.#....T#..MT..MM..M"
  , "Mmm~mmmm~rrmrrmmmmrAAA::A:::::::A::::..M..M..M....#.....#MM.M.###.T......M"
  , "Mrmrmmrr~rrmmmmmm~rAA:::::::A::::::A:M..M..MMMMM..#..MMT#MM..M..#..M..MMMM"
  , "M~mmmmmmmr~rmmmrmmr:::::::::A::::A:::M..M...M..M..#.MTM.#########........M"
  , "Mmmmmmmrmmrmmmmmmr~:::A::A:A::::A::AA...M...M..M..#..M.M........#.......MM"
  , "MmmmmmmrmrmmmmmmmmmA::A::::A::::A::::...M.MMM.....#..M..........V........M"
  , "Mmmmrmmmmmmmmm~mmmr::::AA:::::::::A::M...MTM.M..MM#.M.M.M................M"
  , "Mmrmmmmmmrmmmm~mmmm::A::::A:A:A:AA:::.M.MTM.......#MM...MMM.M.......M....M"
  , "MmmmmmmmmmrmmmmmmmrAA::A::::Z::A:::::MM.MTM.......6...M....MMM...M...M.MMM"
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
  , "BBBB____________DBBBB"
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
  , "B__________________DB"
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
  , "AD::::::::::::::::::A"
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
  , "M__________________DM"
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
  , "M_BBB__M___D_M__BBB_M"
  , "M______M_____M______M"
  , "MM_____MMM_MMM_____MM"
  , "MMM_BBB_______BBB_MMM"
  , "MMM_BBB___M___BBB_MMM"
  , "MMMM______M______MMMM"
  , "MMMMMMMMM___MMMMMMMMM"
  , "MMMMMMMMMMEMMMMMMMMMM"
  ]

||| Garm, 21 by 15: only men are let in.
export
garmRows : List String
garmRows =
  [ "TTTTTTTTTTTTTTTTTTTTT"
  , "TTBBiBBTTTDTTTBBsBBTT"
  , "TT_________________TT"
  , "T__BBBB_T___T_BBBB__T"
  , "T__BBBt_T___T_pBBB__T"
  , "T___________________T"
  , "T_BB_TTT_____TTT_BB_T"
  , "T_BB_T_________T_BB_T"
  , "T____T_________T____T"
  , "TT___TTT_____TTT___TT"
  , "TTT_BBB_______BBB_TTT"
  , "TTT_BBB___T___BBB_TTT"
  , "TTTT______T______TTTT"
  , "TTTTTTTTT___TTTTTTTTT"
  , "TTTTTTTTTTETTTTTTTTTT"
  ]

||| Selene, 21 by 15: only women are let in.
export
seleneRows : List String
seleneRows =
  [ "hhhhhhhhhhhhhhhhhhhhh"
  , "hhBBsBBhhhhhhhBBiBBhh"
  , "hh_________________hh"
  , "h__BBBB_h___h_BBBB__h"
  , "h__BBBp_h_D_h_tBBB__h"
  , "h___________________h"
  , "h_BB_hhh_____hhh_BB_h"
  , "h_BB_h_________h_BB_h"
  , "h____h_________h____h"
  , "hh___hhh_____hhh___hh"
  , "hhh_BBB_______BBB_hhh"
  , "hhh_BBB___h___BBB_hhh"
  , "hhhh______h______hhhh"
  , "hhhhhhhhh___hhhhhhhhh"
  , "hhhhhhhhhhEhhhhhhhhhh"
  ]

||| Raul, 21 by 15: the town of the casino, deep in the southern desert.
export
raulRows : List String
raulRows =
  [ "BBBBBBBBBBBBBBBBBBBBB"
  , "BBBBiBBBBBcBBBBBsBBBB"
  , "BB_________________BB"
  , "B__BBBB_h___h_BBBB__B"
  , "B__BBBt_h___h_pBBB__B"
  , "B___________________B"
  , "B_BB_BBB_____BBB_BB_B"
  , "B_BB_B_________B_BB_B"
  , "B____B_________B____B"
  , "BB___BBB_____BBB___BB"
  , "BBB_BBB_______BBB_BBB"
  , "BBB_BuB___h___BBB_BBB"
  , "BBBB______h______BBBB"
  , "BBBBBBBBB___BBBBBBBBB"
  , "BBBBBBBBBBEBBBBBBBBBB"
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
mareMap, sahalMap, nordMap, karstMap, garmMap, seleneMap : Nat
mareMap = 9
sahalMap = 10
nordMap = 11
karstMap = 12
garmMap = 34
seleneMap = 35

export
raulMap : Nat
raulMap = 41

||| The chests of the M15 dungeons.
export
depthChests : List (Nat, Pos, ChestSpec)
depthChests =
  [ (38, MkPos 0 2, MkChest (Gold 500) False)
  , (38, MkPos 12 0, MkChest (Found Elixir) False)
  , (38, MkPos 12 10, MkChest (Gold 700) True)
  , (39, MkPos 0 0, MkChest (Found BrassCog) False)
  , (40, MkPos 0 4, MkChest (Found (Gear MirrorShield)) False)
  , (40, MkPos 0 0, MkChest (Found (Gear LordPlate)) False)
  , (42, MkPos 7 5, MkChest (Found ReturnScroll) False)
  , (43, MkPos 4 1, MkChest (Gold 300) False)
  , (36, MkPos 10 8, MkChest (Gold 600) False)
  , (37, MkPos 12 0, MkChest (Gold 800) True)
  , (37, MkPos 0 6, MkChest (Found Elixir) False)
  , (13, MkPos 10 1, MkChest (Gold 60) False)
  , (13, MkPos 2 6, MkChest (Found Potion) False)
  , (14, MkPos 0 0, MkChest (Found Antidote) False)
  , (14, MkPos 4 6, MkChest (Gold 120) True)
  , (15, MkPos 2 2, MkChest (Gold 150) False)
  , (15, MkPos 10 4, MkChest (Found Potion) True)
  , (16, MkPos 0 0, MkChest (Found (Gear CoralMail)) False)
  , (16, MkPos 8 2, MkChest (Gold 250) False)
  , (16, MkPos 6 8, MkChest (Found Potion) False)
  , (17, MkPos 0 0, MkChest (Gold 200) True)
  , (17, MkPos 10 0, MkChest (Found Antidote) False)
  , (18, MkPos 4 4, MkChest (Found (Gear HolyMace)) False)
  , (18, MkPos 5 8, MkChest (Gold 600) False)
  , (19, MkPos 4 4, MkChest (Gold 180) False)
  , (19, MkPos 8 8, MkChest (Found Potion) False)
  , (20, MkPos 0 0, MkChest (Gold 400) False)
  , (20, MkPos 10 8, MkChest (Found Potion) True)
  , (21, MkPos 8 2, MkChest (Gold 300) False)
  , (21, MkPos 2 6, MkChest (Found Potion) False)
  , (22, MkPos 0 0, MkChest (Gold 500) True)
  , (22, MkPos 10 0, MkChest (Found (Gear Mithril)) False)
  , (22, MkPos 2 6, MkChest (Found Antidote) False)
  , (23, MkPos 12 0, MkChest (Gold 150) False)
  , (24, MkPos 0 0, MkChest (Found Potion) False)
  , (24, MkPos 12 0, MkChest (Found Antidote) False)
  , (24, MkPos 5 8, MkChest (Gold 300) False)
  , (24, MkPos 7 8, MkChest (Gold 250) True)
  , (25, MkPos 2 2, MkChest (Found (Unknown CursedBlade)) False)
  , (25, MkPos 10 2, MkChest (Found Potion) True)
  , (26, MkPos 0 0, MkChest (Found (Unknown MirrorShield)) False)
  , (27, MkPos 2 2, MkChest (Found Potion) False)
  , (27, MkPos 10 2, MkChest (Gold 500) False)
  , (27, MkPos 6 6, MkChest (Found (Unknown Mithril)) False)
  , (28, MkPos 4 4, MkChest (Found (Unknown Katana)) False)
  , (28, MkPos 10 6, MkChest (Found Potion) False)
  , (29, MkPos 0 0, MkChest (Gold 500) True)
  , (29, MkPos 12 4, MkChest (Found (Unknown LordPlate)) False)
  , (30, MkPos 2 2, MkChest (Gold 600) False)
  , (30, MkPos 10 2, MkChest (Found Elixir) False)
  , (30, MkPos 2 8, MkChest (Found (Unknown RuneBlade)) False)
  , (30, MkPos 10 8, MkChest (Gold 800) True)
  , (31, MkPos 12 0, MkChest (Found (Unknown Shuriken)) False)
  , (31, MkPos 4 6, MkChest (Found Potion) False)
  , (32, MkPos 12 0, MkChest (Found (Unknown CursedMail)) True)
  , (32, MkPos 2 8, MkChest (Found (Unknown FlameSword)) False)
  , (33, MkPos 0 0, MkChest (Gold 1000) False)
  , (33, MkPos 12 0, MkChest (Found Elixir) False)
  , (33, MkPos 0 8, MkChest (Found (Unknown MithrilHelm)) False)
  , (33, MkPos 12 8, MkChest (Gold 1000) True)
  ]

||| Where the warps of the castle and the chutes of the volcano lead.
||| The levers, plates and shutter floors of the Clockwork Manor.
||| Made by tools/depths.py --manor.
export
manorSwitches : List ((Nat, Pos), Switch)
manorSwitches =
  [ ((38, MkPos 4 2), Pulls [(MkPos 9 1, West)])
  , ((38, MkPos 7 0), Pulls [(MkPos 4 0, West), (MkPos 8 1, West)])
  , ((38, MkPos 7 2), Pulls [(MkPos 4 0, West), (MkPos 9 1, West)])
  , ((38, MkPos 5 0), Shuts [(MkPos 4 0, West)])
  , ((39, MkPos 5 6), Opens [(MkPos 8 5, West)])
  , ((40, MkPos 2 2), Pulls [(MkPos 7 2, West)])
  , ((40, MkPos 5 2), Shuts [(MkPos 7 2, West)])
  ]

||| The riddle doors of the Clockwork Manor, from both sides.
||| Made by tools/depths.py --manor.
export
manorRiddles : List ((Nat, Pos, Dir), (Nat, Nat))
manorRiddles =
  [ ((39, MkPos 1 0, West), (0, 1))
  , ((39, MkPos 0 0, East), (0, 1))
  , ((40, MkPos 1 4, West), (2, 1))
  , ((40, MkPos 0 4, East), (2, 1))
  , ((40, MkPos 10 2, West), (1, 2))
  , ((40, MkPos 9 2, East), (1, 2))
  ]

||| The levers, plates and shutter floor of Raul's jail.
||| Made by tools/depths.py --manor --jail.
export
jailSwitches : List ((Nat, Pos), Switch)
jailSwitches =
  [ ((42, MkPos 1 10), Pulls [(MkPos 0 1, North)])
  , ((42, MkPos 10 10), Pulls [(MkPos 9 10, West), (MkPos 0 1, North)])
  , ((43, MkPos 0 0), Pulls [(MkPos 2 0, West)])
  , ((43, MkPos 7 4), Shuts [(MkPos 6 4, West)])
  , ((43, MkPos 1 5), Opens [(MkPos 6 4, West)])
  ]

||| The riddle door of Raul's jail, from both sides.
||| Made by tools/depths.py --manor --jail.
export
jailRiddles : List ((Nat, Pos, Dir), (Nat, Nat))
jailRiddles =
  [ ((43, MkPos 10 9, West), (3, 2))
  , ((43, MkPos 9 9, East), (3, 2))
  ]

||| Made by tools/depths.py --warps.
export
depthWarps : List ((Nat, Pos), (Nat, Pos))
depthWarps =
  [ ((29, MkPos 2 6), (29, MkPos 12 0))
  , ((31, MkPos 9 4), (32, MkPos 9 4))
  , ((32, MkPos 8 8), (33, MkPos 8 8))
  , ((37, MkPos 0 9), (37, MkPos 4 8))
  ]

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
||| column of the second row), the stronger, and the far regions have
||| beasts of their own: yetis in the snow, lizardmen in the marsh,
||| golems and fire giants in the south-eastern mountains.
zonesOf : List (Nat, (Int, Int, Int, Int), List MonsterKind)
zonesOf =
  concatMap (\by => map (\bx => (worldMap, (1 + 18 * bx, 1 + 12 * by, 18 + 18 * bx, 12 + 12 * by), tier (dist bx by) ++ local bx by (dist bx by))) [0 .. 3]) [0 .. 3]
  where
    dist : Int -> Int -> Nat
    dist bx by = cast (abs (bx - 1) + abs (by - 1))
    tier : Nat -> List MonsterKind
    tier 0 = [Slime, GiantRat, Bat, Kobold]
    tier 1 = [Kobold, Skeleton, Bat, Zombie]
    tier 2 = [Skeleton, Zombie, Ogre, Wraith]
    tier _ = [Ogre, Wraith, Troll, Salamander]
    local : Int -> Int -> Nat -> List MonsterKind
    local 3 0 _ = [Yeti, DeathKnight]
    local bx by d =
      (if by == 0 && d >= 2 then [Yeti] else [])
      ++ (if bx == 0 && by >= 2 then [Lizardman] else [])
      ++ (if bx >= 2 && by >= 2 && d >= 3 then [Golem, FireGiant] else [])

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
  garm <- parseWorld "Garm" garmRows
  selene <- parseWorld "Selene" seleneRows
  f4 <- parseLevel "B4" floor4
  f5 <- parseLevel "B5" floor5
  townGate <- worldCell 'H'
  (lindenGate, lindenDoors) <- townDoors "Linden" townMap townRows
  (mareGate, mareDoors) <- townDoors "Mare" mareMap mareRows
  (sahalGate, sahalDoors) <- townDoors "Sahal" sahalMap sahalRows
  (nordGate, nordDoors) <- townDoors "Nord" nordMap nordRows
  (karstGate, karstDoors) <- townDoors "Karst" karstMap karstRows
  (garmGate, garmDoors) <- townDoors "Garm" garmMap garmRows
  (seleneGate, seleneDoors) <- townDoors "Selene" seleneMap seleneRows
  (raulGate, raulDoors) <- townDoors "Raul" raulMap raulRows
  raulCasino <- cellIn "Raul" raulRows 'c'
  raulDen <- cellIn "Raul" raulRows 'u'
  raulCell <- worldCell 'Z'
  raul <- parseWorld "Raul" raulRows
  mareCell <- worldCell 'Q'
  sahalCell <- worldCell 'R'
  nordCell <- worldCell 'U'
  karstCell <- worldCell 'V'
  garmCell <- worldCell 'X'
  seleneCell <- worldCell 'Y'
  gate1 <- worldCell '1'
  gate2 <- worldCell '2'
  in1 <- upStair "B1" f1
  in2 <- upStair "T1" t1
  lSewer1 <- map ({ look := rock }) (parseLevel "Sewer B1" sewer1)
  lSewer2 <- map ({ look := rock }) (parseLevel "Sewer B2" sewer2)
  lWreck1 <- map ({ look := rock }) (parseLevel "Wreck B1" wreck1)
  lWreck2 <- map ({ look := rock }) (parseLevel "Wreck B2" wreck2)
  lTomb1 <- map ({ look := Indoor SandstoneFloor SandstoneWall }) (parseLevel "Tomb B1" tomb1)
  lTomb2 <- map ({ look := Indoor SandstoneFloor SandstoneWall }) (parseLevel "Tomb B2" tomb2)
  lIceCave1 <- map ({ look := rock }) (parseLevel "IceCave B1" iceCave1)
  lIceCave2 <- map ({ look := rock }) (parseLevel "IceCave B2" iceCave2)
  lMine1 <- map ({ look := rock }) (parseLevel "Mine B1" mine1)
  lMine2 <- map ({ look := rock }) (parseLevel "Mine B2" mine2)
  lShrine1 <- map ({ look := rock }) (parseLevel "Shrine B1" shrine1)
  lShrine2 <- map ({ look := rock }) (parseLevel "Shrine B2" shrine2)
  lFrostKeep1 <- map ({ look := rock }) (parseLevel "FrostKeep B1" frostKeep1)
  lFrostKeep2 <- map ({ look := rock }) (parseLevel "FrostKeep B2" frostKeep2)
  lFrostKeep3 <- map ({ look := rock }) (parseLevel "FrostKeep B3" frostKeep3)
  lCastle1 <- map ({ look := rock }) (parseLevel "Castle B1" castle1)
  lCastle2 <- map ({ look := rock }) (parseLevel "Castle B2" castle2)
  lCastle3 <- map ({ look := rock }) (parseLevel "Castle B3" castle3)
  lVolcano1 <- map ({ look := Indoor SandstoneFloor SandstoneWall }) (parseLevel "Volcano B1" volcano1)
  lVolcano2 <- map ({ look := Indoor SandstoneFloor SandstoneWall }) (parseLevel "Volcano B2" volcano2)
  lVolcano3 <- map ({ look := Indoor SandstoneFloor SandstoneWall }) (parseLevel "Volcano B3" volcano3)
  lSpring1 <- map ({ look := rock }) (parseLevel "Spring B1" spring1)
  lSpring2 <- map ({ look := rock }) (parseLevel "Spring B2" spring2)
  lManor1 <- map ({ look := rock }) (parseLevel "Manor B1" manor1)
  lManor2 <- map ({ look := rock }) (parseLevel "Manor B2" manor2)
  lManor3 <- map ({ look := rock }) (parseLevel "Manor B3" manor3)
  inManor <- upStair "Manor B1" lManor1
  lJail1 <- map ({ look := rock }) (parseLevel "Jail B1" jail1)
  lJail2 <- map ({ look := rock }) (parseLevel "Jail B2" jail2)
  outJail <- upStair "Jail B1" lJail1
  doorManor <- cellIn "Manor" world '7'
  inSewer <- upStair "Sewer B1" lSewer1
  inWreck <- upStair "Wreck B1" lWreck1
  inTomb <- upStair "Tomb B1" lTomb1
  inIceCave <- upStair "IceCave B1" lIceCave1
  inMine <- upStair "Mine B1" lMine1
  inShrine <- upStair "Shrine B1" lShrine1
  inFrostKeep <- upStair "FrostKeep B1" lFrostKeep1
  inCastle <- upStair "Castle B1" lCastle1
  inVolcano <- upStair "Volcano B1" lVolcano1
  inSpring <- upStair "Spring B1" lSpring1
  outSpring <- case filter (\p => not (elem p (findAll DownStairs lSpring1))) (findAll UpStairs lSpring2) of
                 [p] => Right p
                 _ => Left "Spring B2: needs one up stair to Selene"
  doorSpringGarm <- cellIn "Spring" garmRows 'D'
  doorSpringSelene <- cellIn "Spring" seleneRows 'D'
  doorSewer <- cellIn "Sewer" townRows 'D'
  doorWreck <- cellIn "Wreck" mareRows 'D'
  doorTomb <- cellIn "Tomb" sahalRows 'D'
  doorIceCave <- cellIn "IceCave" nordRows 'D'
  doorMine <- cellIn "Mine" karstRows 'D'
  doorShrine <- cellIn "Shrine" world '3'
  doorFrostKeep <- cellIn "FrostKeep" world '4'
  doorCastle <- cellIn "Castle" world '5'
  doorVolcano <- cellIn "Volcano" world '6'
  let floors = [f1, f2, f3, w, t1, t2, tw, f4, f5, mare, sahal, nord, karst
                , lSewer1, lSewer2, lWreck1, lWreck2, lTomb1, lTomb2, lIceCave1, lIceCave2, lMine1, lMine2, lShrine1, lShrine2, lFrostKeep1, lFrostKeep2, lFrostKeep3, lCastle1, lCastle2, lCastle3, lVolcano1, lVolcano2, lVolcano3
                , garm, selene, lSpring1, lSpring2, lManor1, lManor2, lManor3, raul, lJail1, lJail2]
      gate = snd lindenGate
      links = both (worldMap, gate1) (labyrinthB1, in1) ++ both (worldMap, gate2) (templeB1, in2)
              ++ both (worldMap, townGate) lindenGate ++ both (worldMap, mareCell) mareGate
              ++ both (worldMap, sahalCell) sahalGate ++ both (worldMap, nordCell) nordGate
              ++ both (worldMap, karstCell) karstGate
              ++ both (worldMap, garmCell) garmGate ++ both (worldMap, seleneCell) seleneGate
              ++ both (worldMap, raulCell) raulGate
              -- the way out of the jail; there is no way in
              ++ [((42, outJail), (worldMap, raulCell))] ++ stairs floors 42 43
              ++ both (garmMap, doorSpringGarm) (36, inSpring) ++ both (seleneMap, doorSpringSelene) (37, outSpring)
              ++ stairs floors 36 37
              ++ both (worldMap, doorManor) (38, inManor) ++ stairs floors 38 39 ++ stairs floors 39 40
              ++ both (townMap, doorSewer) (13, inSewer)
              ++ both (mareMap, doorWreck) (15, inWreck)
              ++ both (sahalMap, doorTomb) (17, inTomb)
              ++ both (nordMap, doorIceCave) (19, inIceCave)
              ++ both (karstMap, doorMine) (21, inMine)
              ++ both (worldMap, doorShrine) (23, inShrine)
              ++ both (worldMap, doorFrostKeep) (25, inFrostKeep)
              ++ both (worldMap, doorCastle) (28, inCastle)
              ++ both (worldMap, doorVolcano) (31, inVolcano)
              ++ stairs floors 13 14 ++ stairs floors 15 16 ++ stairs floors 17 18 ++ stairs floors 19 20 ++ stairs floors 21 22 ++ stairs floors 23 24 ++ stairs floors 25 26 ++ stairs floors 26 27 ++ stairs floors 28 29 ++ stairs floors 29 30 ++ stairs floors 31 32 ++ stairs floors 32 33
              ++ stairs floors 0 1 ++ stairs floors 1 2 ++ stairs floors 2 labyrinthB4
              ++ stairs floors labyrinthB4 labyrinthB5 ++ stairs floors 4 5
      doors = lindenDoors ++ mareDoors ++ sahalDoors ++ nordDoors ++ karstDoors ++ garmDoors ++ seleneDoors
              ++ raulDoors ++ [((raulMap, raulCasino), Casino), ((raulMap, raulDen), Den)]
  pure (MkDungeon floors (chestTable ++ templeChests ++ depthChests) (townMap, gate, North) (townMap, gate) doors links
          [ Depth Labyrinth 0, Depth Labyrinth 1, Depth Labyrinth 2, Overworld, Depth Temple 0, Depth Temple 1, Town Linden
          , Depth Labyrinth 3, Depth Labyrinth 4, Town Mare, Town Sahal, Town Nord, Town Karst
          , Depth Sewer 0, Depth Sewer 1, Depth Wreck 0, Depth Wreck 1, Depth Tomb 0, Depth Tomb 1, Depth IceCave 0, Depth IceCave 1, Depth Mine 0, Depth Mine 1, Depth Shrine 0, Depth Shrine 1, Depth FrostKeep 0, Depth FrostKeep 1, Depth FrostKeep 2, Depth Castle 0, Depth Castle 1, Depth Castle 2, Depth Volcano 0, Depth Volcano 1, Depth Volcano 2
          , Town Garm, Town Selene, Depth Spring 0, Depth Spring 1, Depth Manor 0, Depth Manor 1, Depth Manor 2, Town Raul, Depth Jail 0, Depth Jail 1 ]
          [ [Slime, GiantRat, Kobold, Skeleton]
          , [Kobold, Skeleton, Bat, Zombie]
          , [Skeleton, Bat, Zombie, Ogre]
          , [Slime, GiantRat, Bat, Kobold]
          , [Kobold, Skeleton, Bat, Zombie]
          , [Skeleton, Zombie, Ogre]
          , []
          , [Skeleton, Ogre, Wraith, Troll, Salamander]
          , [Wraith, Troll, Salamander, DarkMage]
          , [], [], [], []
          , [Slime, GiantRat, Bat]
          , [GiantRat, Kobold, Zombie]
          , [Zombie, Skeleton, Bat, Lizardman]
          , [Zombie, Lizardman, Wraith]
          , [Skeleton, Zombie, Mummy]
          , [Mummy, Wraith, Skeleton]
          , [Bat, Yeti, Wraith]
          , [Yeti, Troll, Wraith]
          , [Kobold, Ogre, Golem]
          , [Golem, Troll, Salamander]
          , [Lizardman, Zombie, Slime]
          , [Lizardman, Wraith, Ogre]
          , [Yeti, Skeleton, Wraith]
          , [Yeti, Wraith, DeathKnight]
          , [DeathKnight, Yeti, DarkMage]
          , [Ogre, Skeleton, Golem]
          , [Golem, DeathKnight, DarkMage]
          , [DeathKnight, Golem, DarkMage]
          , [Salamander, Ogre, Troll]
          , [Salamander, FireGiant, Troll]
          , [FireGiant, Salamander, DarkMage]
          , [], []
          , [Lizardman, Mummy, TimeWraith, Succubus, Incubus]
          , [Mummy, TimeWraith, DarkMage, Succubus, Incubus]
          , [CogSpider, Automaton, Golem]
          , [Automaton, CogSpider, DarkMage]
          , [Automaton, Golem, DeathKnight]
          , []
          , [Watchman, Kobold, GiantRat]
          , [Watchman, Skeleton, Zombie] ]
          [ ((townMap, MkPos 2 6), Elder), ((townMap, MkPos 18 6), Guard)
          , ((townMap, MkPos 7 2), Traveler), ((townMap, MkPos 13 10), Scholar)
          , ((mareMap, MkPos 10 4), Fisher), ((mareMap, MkPos 4 9), Sailor)
          , ((sahalMap, MkPos 10 7), Nomad), ((sahalMap, MkPos 5 10), Seer)
          , ((nordMap, MkPos 10 8), Hunter), ((nordMap, MkPos 2 9), Smith)
          , ((karstMap, MkPos 10 7), Miner), ((karstMap, MkPos 6 12), Hermit) ]
          [ ((0, MkPos 2 8), 0), ((1, MkPos 0 6), 1), ((2, MkPos 5 0), 2)
          , ((labyrinthB4, MkPos 3 7), 3), ((labyrinthB5, MkPos 6 4), 4), ((5, MkPos 2 1), 5)
          , ((13, MkPos 1 0), 6), ((15, MkPos 9 0), 7), ((17, MkPos 6 8), 8), ((19, MkPos 6 8), 9), ((21, MkPos 1 0), 10), ((23, MkPos 1 10), 11), ((25, MkPos 6 9), 12), ((28, MkPos 1 10), 13), ((31, MkPos 6 9), 14)
          , ((38, MkPos 1 0), 15), ((39, MkPos 4 5), 16) ]
          [ (worldMap, MkPos 20 16), (worldMap, MkPos 24 17), (worldMap, MkPos 30 20), (worldMap, MkPos 35 21) ]
          [ (Linden, lindenGate), (Mare, mareGate), (Sahal, sahalGate), (Nord, nordGate), (Karst, karstGate), (Garm, garmGate), (Selene, seleneGate), (Raul, raulGate) ]
          zonesOf depthWarps (manorSwitches ++ jailSwitches) (manorRiddles ++ jailRiddles))

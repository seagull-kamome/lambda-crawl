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
  [ "MMMMMMMMMMMMMMMMMMMM"
  , "MTTTTTTTTTT~~~~~~~~M"
  , "MT,,,T,,1TT~=====~~M"
  , "MT,T,T,TTTT~=~~~=~~M"
  , "MT,T,,,T,,T~=~~~===M"
  , "MT,TTT,,,T,~=~~~~~=M"
  , "MT,,,,,T,,,~=====~=M"
  , "MTTTTT,TTT.~=~~~~~=M"
  , "Mh.....,.....=.....M"
  , "Mh..H.....hh.......M"
  , "M::::::..:::::::A::M"
  , "M:AA:::A:::AA::2:A:M"
  , "M::A:::::A:::::::::M"
  , "MMMMMMMMMMMMMMMMMMMM"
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
  [ "BBBBBBBBBBB"
  , "BBiBBBBBsBB"
  , "B_________B"
  , "B_BBB_BBB_B"
  , "B_________B"
  , "BBtBBEBBpBB"
  , "BBBBBBBBBBB"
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

||| The one cell of `c` in the town.
townCell : Char -> Either String Pos
townCell c = case cellsOf c townRows of
  [p] => Right p
  _ => Left ("town: needs exactly one " ++ pack [c])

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
  f4 <- parseLevel "B4" floor4
  f5 <- parseLevel "B5" floor5
  townGate <- worldCell 'H'
  gate <- townCell 'E'
  inn <- townCell 'i'
  shop <- townCell 's'
  chapel <- townCell 't'
  tavern <- townCell 'p'
  gate1 <- worldCell '1'
  gate2 <- worldCell '2'
  in1 <- upStair "B1" f1
  in2 <- upStair "T1" t1
  let floors = [f1, f2, f3, w, t1, t2, tw, f4, f5]
      links = both (worldMap, gate1) (labyrinthB1, in1) ++ both (worldMap, gate2) (templeB1, in2)
              ++ both (worldMap, townGate) (townMap, gate)
              ++ stairs floors 0 1 ++ stairs floors 1 2 ++ stairs floors 2 labyrinthB4
              ++ stairs floors labyrinthB4 labyrinthB5 ++ stairs floors 4 5
      doors = [((townMap, inn), Inn), ((townMap, shop), Shop), ((townMap, chapel), Chapel), ((townMap, tavern), Tavern)]
  pure (MkDungeon floors (chestTable ++ templeChests) (townMap, gate, North) (townMap, gate) doors links
          [ Depth Labyrinth 0, Depth Labyrinth 1, Depth Labyrinth 2, Overworld, Depth Temple 0, Depth Temple 1, Town Linden
          , Depth Labyrinth 3, Depth Labyrinth 4 ]
          [ [Slime, GiantRat, Kobold, Skeleton]
          , [Kobold, Skeleton, Bat, Zombie]
          , [Skeleton, Bat, Zombie, Ogre]
          , [Slime, GiantRat, Bat, Kobold]
          , [Kobold, Skeleton, Bat, Zombie]
          , [Skeleton, Zombie, Ogre]
          , []
          , [Skeleton, Ogre, Wraith, Troll, Salamander]
          , [Wraith, Troll, Salamander, DarkMage] ]
          [ ((townMap, MkPos 1 3), Elder), ((townMap, MkPos 9 3), Guard)
          , ((townMap, MkPos 3 2), Traveler), ((townMap, MkPos 3 4), Scholar) ]
          [ ((0, MkPos 2 8), 0), ((1, MkPos 0 6), 1), ((2, MkPos 5 0), 2)
          , ((labyrinthB4, MkPos 3 7), 3), ((labyrinthB5, MkPos 6 4), 4), ((5, MkPos 2 1), 5) ]
          [ (worldMap, MkPos 2 4), (worldMap, MkPos 6 5), (worldMap, MkPos 12 8), (worldMap, MkPos 17 9) ]
          [ (Linden, (townMap, gate)) ]
          [])

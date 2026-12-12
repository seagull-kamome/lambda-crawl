||| The hand-made dungeon: three floors and the contents of their chests.
|||
||| The down stairs of a floor and the up stairs of the floor below are at
||| the same cell, and the up stairs of the first floor are the entrance.
module LambdaCrawl.Core.Maps

import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level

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
  , "|$ . . .|. . . . .D$|"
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
  ]

public export
startAt : (Pos, Dir)
startAt = (MkPos 0 8, North)

export
dungeon : Either String Dungeon
dungeon = do
  f1 <- parseLevel "B1" floor1
  f2 <- parseLevel "B2" floor2
  f3 <- parseLevel "B3" floor3
  pure (MkDungeon [f1, f2, f3] chestTable startAt)

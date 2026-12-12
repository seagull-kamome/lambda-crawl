||| The hand-made levels.
module LambdaCrawl.Core.Maps

import LambdaCrawl.Core.Geometry

%default total

||| The first floor: 10 x 9 cells.  The party starts in the bottom-left
||| corner, facing north.
public export
floor1 : List String
floor1 =
  [ "+-+-+-+-+-+-+-+-+-+-+"
  , "|. . . . .|. . . . .|"
  , "+ +-+-+-+ + +-+-+-+ +"
  , "|.|. . .|.|.|. . .|.|"
  , "+ + +-+ + + + +-+ + +"
  , "|.|.|.D.|. . .|.|.|.|"
  , "+ + + +-+-+-+-+ + + +"
  , "|. .|. . . . . .|. .|"
  , "+-+ +-+-+D+-+-+ +-+ +"
  , "|. . . .|.|. . . .|.|"
  , "+ +-+-+ + + +-+-+ + +"
  , "|.|. .|. .|.|. .D.|.|"
  , "+ + + +-+-+ + + +-+ +"
  , "|. .|. . . .|.|. . .|"
  , "+-+-+-+ +-+-+ +-+-+-+"
  , "|. . . . .D. . . . .|"
  , "+ +-+-+-+-+-+-+-+-+ +"
  , "|. . . . . . . . . .|"
  , "+-+-+-+-+-+-+-+-+-+-+"
  ]

public export
floor1Start : (Pos, Dir)
floor1Start = (MkPos 0 8, North)

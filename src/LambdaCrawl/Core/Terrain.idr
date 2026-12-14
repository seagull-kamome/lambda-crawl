||| What the ground and the walls are made of.  Terrain only changes how
||| things look and where the outside world can be walked; it is never
||| saved, since it comes from the map definitions.
module LambdaCrawl.Core.Terrain

%default total

||| Ground that can be walked on.
public export
data Ground = StoneFloor | SandstoneFloor | Meadow | ForestPath | Boardwalk | Sand | Cobble | Road | Snow | Marsh

public export
Eq Ground where
  StoneFloor == StoneFloor = True
  SandstoneFloor == SandstoneFloor = True
  Meadow == Meadow = True
  ForestPath == ForestPath = True
  Boardwalk == Boardwalk = True
  Sand == Sand = True
  Cobble == Cobble = True
  Road == Road = True
  Snow == Snow = True
  Marsh == Marsh = True
  _ == _ = False

public export
Show Ground where
  show StoneFloor = "StoneFloor"
  show SandstoneFloor = "SandstoneFloor"
  show Meadow = "Meadow"
  show ForestPath = "ForestPath"
  show Boardwalk = "Boardwalk"
  show Sand = "Sand"
  show Cobble = "Cobble"
  show Road = "Road"
  show Snow = "Snow"
  show Marsh = "Marsh"

||| What stops the party; drawn as a wall.
public export
data Barrier = StoneWall | SandstoneWall | Hedge | Trees | DeepWater | Dune | Mountain | Building | Pines | Reeds

public export
Eq Barrier where
  StoneWall == StoneWall = True
  SandstoneWall == SandstoneWall = True
  Hedge == Hedge = True
  Trees == Trees = True
  DeepWater == DeepWater = True
  Dune == Dune = True
  Mountain == Mountain = True
  Building == Building = True
  Pines == Pines = True
  Reeds == Reeds = True
  _ == _ = False

public export
Show Barrier where
  show StoneWall = "StoneWall"
  show SandstoneWall = "SandstoneWall"
  show Hedge = "Hedge"
  show Trees = "Trees"
  show DeepWater = "DeepWater"
  show Dune = "Dune"
  show Mountain = "Mountain"
  show Building = "Building"
  show Pines = "Pines"
  show Reeds = "Reeds"

||| A barrier that only rises to the horizon: the sky shows above it.
export
low : Barrier -> Bool
low DeepWater = True
low _ = False

||| One cell of the outside world.
public export
data Cell = Walk Ground | Block Barrier

public export
Eq Cell where
  Walk a == Walk b = a == b
  Block a == Block b = a == b
  _ == _ = False

public export
Show Cell where
  show (Walk g) = "Walk " ++ show g
  show (Block b) = "Block " ++ show b

||| How a level looks: indoors, one kind of floor and wall under a
||| ceiling; outdoors, a terrain for every cell under the sky.
public export
data Look = Indoor Ground Barrier | Outdoor (List (List Cell))

export
rock : Look
rock = Indoor StoneFloor StoneWall

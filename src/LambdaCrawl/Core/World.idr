||| The outside world, written one character per cell:
|||
|||     .  meadow       h  hedge
|||     ,  forest path  T  trees
|||     =  boardwalk    ~  deep water
|||     :  sand         A  dune rock
|||                     M  mountain
|||     #  road         P  snowy pines
|||     w  snow         r  reeds
|||     m  marsh
|||     H Q R U V X Y  the towns, 1 to 9 the dungeon entrances (meadow underfoot)
|||     Z  Raul, in the desert (sand underfoot)
|||
||| and the town, of the same characters:
|||
|||     _  cobbles      B  a building
|||     i s t p  the doors of the inn, shop, temple and tavern, c Raul's casino,
|||     u its den below,
|||     D  the way down to the town's dungeon, and
|||     E  the gate out (cobbles underfoot)
|||
||| It is turned into the edge grid of `Core.Level`: every edge next to a
||| blocked cell or the end of the world is a wall, so moving and the
||| first-person view work as indoors.  The terrain is kept as the level's
||| `look`.
module LambdaCrawl.Core.World

import Data.List
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level

%default total

cellOf : Char -> Maybe Cell
cellOf '.' = Just (Walk Meadow)
cellOf 'h' = Just (Block Hedge)
cellOf ',' = Just (Walk ForestPath)
cellOf 'T' = Just (Block Trees)
cellOf '=' = Just (Walk Boardwalk)
cellOf '~' = Just (Block DeepWater)
cellOf ':' = Just (Walk Sand)
cellOf 'A' = Just (Block Dune)
cellOf 'M' = Just (Block Mountain)
cellOf 'H' = Just (Walk Meadow)
cellOf '1' = Just (Walk Meadow)
cellOf '2' = Just (Walk Meadow)
cellOf '3' = Just (Walk Meadow)
cellOf '4' = Just (Walk Meadow)
cellOf '5' = Just (Walk Meadow)
cellOf '6' = Just (Walk Meadow)
cellOf '7' = Just (Walk Meadow)
cellOf '8' = Just (Walk Meadow)
cellOf '9' = Just (Walk Meadow)
cellOf 'Q' = Just (Walk Meadow)
cellOf 'R' = Just (Walk Meadow)
cellOf 'U' = Just (Walk Meadow)
cellOf 'V' = Just (Walk Meadow)
cellOf 'X' = Just (Walk Meadow)
cellOf 'Y' = Just (Walk Meadow)
cellOf 'Z' = Just (Walk Sand)
cellOf '#' = Just (Walk Road)
cellOf 'w' = Just (Walk Snow)
cellOf 'm' = Just (Walk Marsh)
cellOf 'P' = Just (Block Pines)
cellOf 'r' = Just (Block Reeds)
cellOf '_' = Just (Walk Cobble)
cellOf 'B' = Just (Block Building)
cellOf 'i' = Just (Walk Cobble)
cellOf 's' = Just (Walk Cobble)
cellOf 't' = Just (Walk Cobble)
cellOf 'p' = Just (Walk Cobble)
cellOf 'c' = Just (Walk Cobble)
cellOf 'u' = Just (Walk Cobble)
cellOf 'E' = Just (Walk Cobble)
cellOf 'D' = Just (Walk Cobble)
cellOf _ = Nothing

blocked : List (List Cell) -> Int -> Int -> Bool
blocked cells x y =
  if x < 0 || y < 0 then True
  else case getAt (cast y) cells >>= getAt (cast x) of
         Just (Walk _) => False
         _ => True

natsBelow : Nat -> List Nat
natsBelow Z = []
natsBelow (S k) = natsBelow k ++ [k]

||| The grid character at (gx, gy) for these cells.
gridChar : List (List Cell) -> Int -> Int -> Char
gridChar cells gx gy =
  let ev : Int -> Bool
      ev n = n `mod` 2 == 0
  in if ev gx && ev gy then '+'
     else if ev gx  -- a vertical edge between (gx/2 - 1) and gx/2
       then let y = gy `div` 2
            in if blocked cells (gx `div` 2 - 1) y || blocked cells (gx `div` 2) y then '|' else ' '
     else if ev gy
       then let x = gx `div` 2
            in if blocked cells x (gy `div` 2 - 1) || blocked cells x (gy `div` 2) then '-' else ' '
     else if blocked cells (gx `div` 2) (gy `div` 2) then 'X' else '.'

export
parseWorld : String -> List String -> Either String Level
parseWorld name [] = Left (name ++ ": no rows")
parseWorld name rows@(first :: _) =
  let w = length first
      h = length rows
  in if any (\r => length r /= w) rows || w == 0
        then Left (name ++ ": rows differ in length")
        else case traverse (traverse cellOf . unpack) rows of
          Nothing => Left (name ++ ": unknown terrain")
          Just cells =>
            let grid = map (\gy => map (\gx => gridChar cells (cast gx) (cast gy)) (natsBelow (2 * w + 1)))
                           (natsBelow (2 * h + 1))
            in Right (MkLevel name w h grid (Outdoor cells))

||| The cells marked with `c` in world rows, such as the town.
export
cellsOf : Char -> List String -> List Pos
cellsOf c rows =
  concatMap (\(y, r) => map (\(x, _) => MkPos (cast x) (cast y)) (filter ((== c) . snd) (zip (natsBelow (length r)) (unpack r))))
            (zip (natsBelow (length rows)) rows)

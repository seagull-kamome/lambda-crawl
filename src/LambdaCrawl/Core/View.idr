||| What the party can see ahead: for each cell straight in front, the
||| edges that the first-person view draws, and what they are made of.
module LambdaCrawl.Core.View

import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level
import LambdaCrawl.Core.Terrain

%default total

||| The edges of one cell on the line of sight, relative to the facing.
||| `leftFront` is the far edge of the cell to the left, seen through an
||| opening in `left`; `rightFront` likewise.  Each edge has the barrier it
||| is made of, and the cell its ground; `outdoor` puts the sky overhead.
public export
record Band where
  constructor MkBand
  front : Edge
  left : Edge
  right : Edge
  leftFront : Edge
  rightFront : Edge
  ground : Ground
  frontWall : Barrier
  leftWall : Barrier
  rightWall : Barrier
  leftFrontWall : Barrier
  rightFrontWall : Barrier
  outdoor : Bool

public export
Eq Band where
  a == b = a.front == b.front && a.left == b.left && a.right == b.right
           && a.leftFront == b.leftFront && a.rightFront == b.rightFront
           && a.ground == b.ground && a.frontWall == b.frontWall
           && a.leftWall == b.leftWall && a.rightWall == b.rightWall
           && a.leftFrontWall == b.leftFrontWall && a.rightFrontWall == b.rightFrontWall
           && a.outdoor == b.outdoor

public export
Show Band where
  show b = "Band " ++ show b.front ++ " " ++ show b.left ++ " " ++ show b.right
           ++ " " ++ show b.leftFront ++ " " ++ show b.rightFront
           ++ " " ++ show b.ground ++ " " ++ show b.frontWall ++ " " ++ show b.leftWall
           ++ " " ++ show b.rightWall ++ " " ++ show b.leftFrontWall
           ++ " " ++ show b.rightFrontWall ++ " " ++ show b.outdoor

||| A band of the rock dungeon with these edges.
export
rockBand : (front, left, right, leftFront, rightFront : Edge) -> Band
rockBand f l r lf rf = MkBand f l r lf rf StoneFloor StoneWall StoneWall StoneWall StoneWall StoneWall False

export
band : Level -> Dir -> Pos -> Band
band lv d p =
  let l = turnLeft d
      r = turnRight d
  in MkBand (edgeAt lv p d) (edgeAt lv p l) (edgeAt lv p r)
            (edgeAt lv (offset l p) d) (edgeAt lv (offset r p) d)
            (groundAt lv p) (barrierAt lv p d) (barrierAt lv p l) (barrierAt lv p r)
            (barrierAt lv (offset l p) d) (barrierAt lv (offset r p) d)
            (isOutdoor lv)

||| What stands on the floor of the cells ahead that the view shows: a
||| chest or stairs, with the band it is in, nearest first.  The party's own
||| cell and anything past the first edge that is not open are left out;
||| traps and other hidden things are never shown.
export
propsAhead : Nat -> Level -> Pos -> Dir -> List (Nat, Feature)
propsAhead n lv p d = go 0 n p
  where
    shown : Feature -> Bool
    shown Chest = True
    shown UpStairs = True
    shown DownStairs = True
    shown _ = False

    go : Nat -> Nat -> Pos -> List (Nat, Feature)
    go _ Z _ = []
    go i (S k) q =
      let f = featureAt lv q
          here = if i > 0 && shown f then [(i, f)] else []
      in if edgeAt lv q d /= Open then here else here ++ go (S i) k (offset d q)

||| The trees beside the road ahead in the open world: for each band from
||| the first on, until an edge ahead that is not open, a tree on the left
||| or right where the cell beside is open grass or forest path and its
||| place picks it (about one cell in three, always the same cells).
export
treesAhead : Nat -> Level -> Pos -> Dir -> List (Nat, Bool)
treesAhead n lv p d = if not (isOutdoor lv) then [] else go 0 n p
  where
    grassy : Ground -> Bool
    grassy Meadow = True
    grassy ForestPath = True
    grassy _ = False

    tree : Pos -> Dir -> Bool
    tree q side =
      let r = offset side q
      in edgeAt lv q side == Open && grassy (groundAt lv r) && (r.x * 7 + r.y * 13) `mod` 3 == 0

    go : Nat -> Nat -> Pos -> List (Nat, Bool)
    go _ Z _ = []
    go i (S k) q =
      let here = if i == 0 then []
                 else (if tree q (turnLeft d) then [(i, True)] else []) ++ (if tree q (turnRight d) then [(i, False)] else [])
      in if edgeAt lv q d /= Open then here else here ++ go (S i) k (offset d q)

||| The bands of the `n` cells from the party's own cell forward.
export
viewBands : Nat -> Level -> Pos -> Dir -> List Band
viewBands Z _ _ _ = []
viewBands (S k) lv p d = band lv d p :: viewBands k lv (offset d p) d

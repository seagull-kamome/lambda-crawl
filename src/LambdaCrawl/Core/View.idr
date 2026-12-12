||| What the party can see ahead: for each cell straight in front, the
||| edges that the first-person view draws.
module LambdaCrawl.Core.View

import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level

%default total

||| The edges of one cell on the line of sight, relative to the facing.
||| `leftFront` is the far edge of the cell to the left, seen through an
||| opening in `left`; `rightFront` likewise.
public export
record Band where
  constructor MkBand
  front : Edge
  left : Edge
  right : Edge
  leftFront : Edge
  rightFront : Edge

public export
Eq Band where
  a == b = a.front == b.front && a.left == b.left && a.right == b.right
           && a.leftFront == b.leftFront && a.rightFront == b.rightFront

public export
Show Band where
  show b = "Band " ++ show b.front ++ " " ++ show b.left ++ " " ++ show b.right
           ++ " " ++ show b.leftFront ++ " " ++ show b.rightFront

export
band : Level -> Dir -> Pos -> Band
band lv d p =
  let l = turnLeft d
      r = turnRight d
  in MkBand (edgeAt lv p d) (edgeAt lv p l) (edgeAt lv p r)
            (edgeAt lv (offset l p) d) (edgeAt lv (offset r p) d)

||| The bands of the `n` cells from the party's own cell forward.
export
viewBands : Nat -> Level -> Pos -> Dir -> List Band
viewBands Z _ _ _ = []
viewBands (S k) lv p d = band lv d p :: viewBands k lv (offset d p) d

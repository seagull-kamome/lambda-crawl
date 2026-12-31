||| The size of the first-person view in pixels.  Everything is designed
||| at 48 x 40 (`baseView`); a larger view scales the same geometry, so a
||| wider terminal shows the same scene with finer detail.
|||
||| Copyright 2026, Hattori,Hiroki. All rights reserved.
||| This module was licensed by BSD3. see LICENSE file for detail.
module LambdaCrawl.Render.Size

%default total

public export
record ViewSize where
  constructor MkViewSize
  ||| Pixels across.
  w : Int
  ||| Pixels down; even, since a terminal cell shows two.
  h : Int

public export
Eq ViewSize where
  a == b = a.w == b.w && a.h == b.h

public export
Show ViewSize where
  show s = show s.w ++ "x" ++ show s.h

||| The view the game was designed at.
public export
baseView : ViewSize
baseView = MkViewSize 48 40

||| A column of the base view, at this size.
export
scaleX : ViewSize -> Int -> Int
scaleX s x = (x * s.w) `div` baseView.w

||| A row of the base view, at this size.
export
scaleY : ViewSize -> Int -> Int
scaleY s y = (y * s.h) `div` baseView.h

||| The base column a pixel of this size falls on.
export
baseX : ViewSize -> Int -> Int
baseX s x = (x * baseView.w) `div` s.w

||| The base row a pixel of this size falls on.
export
baseY : ViewSize -> Int -> Int
baseY s y = (y * baseView.h) `div` s.h

||| The largest view, keeping the shape of the base view, that fits in
||| `cols` x `rows` terminal cells (two pixels a cell, top and bottom), and
||| never smaller than the base view.
export
fitView : (cols, rows : Int) -> ViewSize
fitView cols rows =
  let h0 = min (2 * rows) ((cols * baseView.h) `div` baseView.w)
      h = max baseView.h (h0 - h0 `mod` 2)
      w = max baseView.w ((h * baseView.w) `div` baseView.h)
  in MkViewSize w h

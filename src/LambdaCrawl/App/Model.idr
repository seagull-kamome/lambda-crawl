||| The application model: the game and the canvases it is drawn into.
module LambdaCrawl.App.Model

import LambdaCrawl.Core.Game
import TermUI.Canvas

%default total

public export
data Msg = Act Command | Redrawn | Exit

public export
record Model where
  constructor MkModel
  game : Game
  ||| The first-person view, `viewW` x `viewH / 2` cells.
  view : Canvas
  ||| The automap, `mapCols` x `mapRows` cells.
  automap : Canvas

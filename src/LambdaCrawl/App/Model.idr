||| The application model: the game and the canvases it is drawn into.
module LambdaCrawl.App.Model

import LambdaCrawl.App.Config
import LambdaCrawl.App.Lang
import LambdaCrawl.App.Menu
import LambdaCrawl.App.Text
import LambdaCrawl.Core.Game
import LambdaCrawl.Render.Size
import LambdaCrawl.Render.Theme
import TermUI.Canvas
import TermUI.Len

%default total

public export
data Msg
  = Act Command
  | Redrawn
  | Exit
  | Open Menu
  | Close        -- Esc in a menu
  | Back         -- Backspace in a menu
  | Pick Nat     -- a digit in a menu, 0-based
  | TypeChar Char  -- a letter of a name being typed
  | Erase        -- Backspace while typing a name
  | Scroll Int   -- through the message history, older when positive
  | Reveal Nat   -- show one more note of a round; the number is the batch
  | Unflash Nat  -- end a flash; the number is the flash's
  | Skip         -- a key while notes are still coming: show them all
  | Failed String  -- writing a file failed
  | Resized Int Int  -- the terminal is now this many columns and rows
  | Canvases Canvas Canvas  -- the view and the automap, drawn at a new size

public export
record Model where
  constructor MkModel
  game : Game
  ||| The first-person view, as wide as its pixels and half as high
  ||| (`viewSizeOf`); 48 x 20 cells at the smallest.
  view : Canvas
  ||| The automap, `mapCols` wide and as high as the panel above the status
  ||| rows (`mapRows` at the smallest).
  automap : Canvas
  ||| The open menu, if any; it lives here, not in the core.
  menu : Menu
  text : Catalog
  ||| The language in use; `settings` holds only what the config file says.
  lang : Lang
  settings : Settings
  colorMode : ColorMode
  configPath : String
  savePath : String
  ||| A problem to show until the next key.
  alert : Maybe String
  ||| The newest notes not shown yet, while a round is told line by line.
  hidden : Nat
  ||| Which telling the pending `Reveal` belongs to; a stale one is ignored.
  batch : Nat
  ||| Whether the newest note shown is lighting up its monsters or member.
  flashing : Bool
  ||| Which flash the pending `Unflash` belongs to; a stale one is ignored.
  flashNo : Nat
  ||| The size of the terminal, in columns and rows.
  cols : Int
  rows : Int

||| A length on the screen as an `Int`.
export
lenInt : Len -> Int
lenInt l = cast (the Integer (cast l))

||| The size of the view in pixels, from its canvas.
export
viewSizeOf : Model -> ViewSize
viewSizeOf m = MkViewSize (lenInt m.view.canvasWidth) (2 * lenInt m.view.canvasHeight)

||| The rows of the panel above the status rows: the automap or the battle.
export
topRows : Model -> Int
topRows m = lenInt m.automap.canvasHeight

||| The smallest terminal the screen fits in.
export
minCols, minRows : Int
minCols = 80
minRows = 24

||| Whether the terminal is too small for the screen.
export
tooSmall : Model -> Bool
tooSmall m = m.cols < minCols || m.rows < minRows

||| The view and the panel's top for a terminal of `cols` x `rows`: the
||| view as large as fits beside the 32 columns of the panel and above
||| the 4 rows below, and the panel's top as high as the view less the
||| status (3 rows) and the party (6 rows).
export
screenFor : (cols, rows : Int) -> (ViewSize, Int)
screenFor cols rows =
  let sz = fitView (cols - 32) (rows - 4)
  in (sz, sz.h `div` 2 - 9)

||| The application model: the game and the canvases it is drawn into.
module LambdaCrawl.App.Model

import LambdaCrawl.App.Config
import LambdaCrawl.App.Lang
import LambdaCrawl.App.Menu
import LambdaCrawl.App.Text
import LambdaCrawl.Core.Game
import LambdaCrawl.Render.Theme
import TermUI.Canvas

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

public export
record Model where
  constructor MkModel
  game : Game
  ||| The first-person view, `viewW` x `viewH / 2` cells.
  view : Canvas
  ||| The automap, `mapCols` x `mapRows` cells.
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

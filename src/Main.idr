module Main

import Data.Maybe
import Data.String
import LambdaCrawl.App.Config
import LambdaCrawl.App.Lang
import LambdaCrawl.App.Draw
import LambdaCrawl.Render.Flash
import LambdaCrawl.App.Menu
import LambdaCrawl.App.Model
import LambdaCrawl.App.Program
import LambdaCrawl.App.Text
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Maps
import LambdaCrawl.Core.Save
import LambdaCrawl.Render.Automap
import LambdaCrawl.Render.Raster
import LambdaCrawl.Render.Theme
import System
import System.Clock
import System.Posix.Errno
import TermUI.Canvas
import TermUI.Len
import TermUI.Program

%default covering

||| The seed of `--seed N`, or one from the clock.
pickSeed : Maybe Bits64 -> IO Bits64
pickSeed (Just s) = pure s
pickSeed Nothing = do
  now <- clockTime UTC
  pure (cast (seconds now * 1000000000 + nanoseconds now))

||| The saved game, `fresh` if there is none, or Nothing if the save is
||| there but cannot be used.
resume : Dungeon -> (fresh : Game) -> SaveFile -> Maybe Game
resume d fresh NoSave = Just fresh
resume d fresh (Saved text) = loadText d text
resume d fresh Unreadable = Nothing

main : IO ()
main = do
  args <- getArgs
  cfg <- configFile
  settings <- readSettings cfg
  Right opts <- pure (parseArgs (drop 1 args))
    | Left err => putStrLn ((catalog settings.lang).argError err)
  let lang = fromMaybe settings.lang opts.lang
      t = catalog lang
  seed <- pickSeed opts.seed
  case dungeon of
    Left err => putStrLn err
    Right d => do
      sp <- saveFile
      saved <- if opts.fresh then pure NoSave else readSave sp
      let fresh = newGame d t.partyNames seed
      (g, alert) <- case resume d fresh saved of
                      Just g => pure (g, Nothing)
                      Nothing => moveAside sp >> pure (fresh, Just t.saveUnreadable)
      -- The smallest screen; the terminal's own size comes as the program starts.
      let (sz, top) = screenFor minCols minRows
      v <- newCanvas (cast sz.w) (cast (sz.h `div` 2))
      m <- newCanvas (cast mapCols) (cast top)
      cm <- maybe detectColor pure (opts.color <|> settings.color)
      drawAll cm sz top v m g Nothing
      r <- runProgram (program (MkModel g v m NoMenu t lang settings cm cfg sp alert 0 0 False 0 minCols minRows))
      case r of
        Left e => putStrLn (t.noTerminal (show e))
        Right _ => putStrLn t.farewell

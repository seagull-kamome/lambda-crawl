module Main

import Data.String
import LambdaCrawl.App.Config
import LambdaCrawl.App.Lang
import LambdaCrawl.App.Draw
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

||| The saved game if there is one that reads, else `fresh`; and an alert
||| when a save was there but broken.
resume : Catalog -> Dungeon -> (fresh : Game) -> Maybe String -> (Game, Maybe String)
resume t d fresh Nothing = (fresh, Nothing)
resume t d fresh (Just text) = maybe (fresh, Just t.saveUnreadable) (\g => (g, Nothing)) (loadText d text)

main : IO ()
main = do
  args <- getArgs
  cfg <- configFile
  settings <- readSettings cfg
  Right opts <- pure (parseArgs (drop 1 args))
    | Left err => putStrLn ((catalog settings.lang).argError err)
  let settings = maybe settings (\l => setLang l settings) opts.lang
      t = catalog settings.lang
  seed <- pickSeed opts.seed
  case dungeon of
    Left err => putStrLn err
    Right d => do
      sp <- saveFile
      saved <- if opts.fresh then pure Nothing else readText sp
      let fresh = newGame d t.partyNames seed
          (g, alert) = resume t d fresh saved
      v <- newCanvas (cast viewW) (cast (viewH `div` 2))
      m <- newCanvas (cast mapCols) (cast mapRows)
      cm <- maybe detectColor pure (opts.color <|> settings.color)
      drawAll cm v m g
      r <- runProgram (program (MkModel g v m NoMenu t settings cm cfg sp alert))
      case r of
        Left e => putStrLn (t.noTerminal (show e))
        Right _ => putStrLn t.farewell

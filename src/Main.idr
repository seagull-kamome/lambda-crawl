module Main

import Data.String
import LambdaCrawl.App.Draw
import LambdaCrawl.App.Menu
import LambdaCrawl.App.Model
import LambdaCrawl.App.Program
import LambdaCrawl.App.Text
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Maps
import LambdaCrawl.Render.Automap
import LambdaCrawl.Render.Raster
import System
import System.Clock
import System.Posix.Errno
import TermUI.Canvas
import TermUI.Len
import TermUI.Program

%default covering

||| `--seed N` fixes the run; otherwise the clock picks one.
seedArg : Catalog -> List String -> IO (Either String Bits64)
seedArg t ("--seed" :: s :: _) =
  pure (maybe (Left (t.badSeed s))
              (\n => Right (cast {to = Bits64} n))
              (parsePositive {a = Integer} s))
seedArg t (_ :: rest) = seedArg t rest
seedArg _ [] = do
  now <- clockTime UTC
  pure (Right (cast (seconds now * 1000000000 + nanoseconds now)))

main : IO ()
main = do
  args <- getArgs
  let t = ja
  Right seed <- seedArg t args
    | Left err => putStrLn err
  case dungeon of
    Left err => putStrLn err
    Right d => do
      let g = newGame d t.partyNames seed
      v <- newCanvas (cast viewW) (cast (viewH `div` 2))
      m <- newCanvas (cast mapCols) (cast mapRows)
      drawAll v m g
      r <- runProgram (program (MkModel g v m NoMenu t))
      case r of
        Left e => putStrLn (t.noTerminal (show e))
        Right _ => putStrLn t.farewell

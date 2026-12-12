module Main

import Data.String
import LambdaCrawl.App.Draw
import LambdaCrawl.App.Model
import LambdaCrawl.App.Program
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Level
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
seedArg : List String -> IO (Either String Bits64)
seedArg ("--seed" :: s :: _) =
  pure (maybe (Left ("--seed には 0 以上の整数を指定してください: " ++ s))
              (\n => Right (cast {to = Bits64} n))
              (parsePositive {a = Integer} s))
seedArg (_ :: rest) = seedArg rest
seedArg [] = do
  now <- clockTime UTC
  pure (Right (cast (seconds now * 1000000000 + nanoseconds now)))

main : IO ()
main = do
  args <- getArgs
  Right seed <- seedArg args
    | Left err => putStrLn err
  case parseLevel "地下1階" floor1 of
    Left err => putStrLn err
    Right lv => do
      let g = newGame lv floor1Start seed
      v <- newCanvas (cast viewW) (cast (viewH `div` 2))
      m <- newCanvas (cast mapCols) (cast mapRows)
      drawAll v m g
      r <- runProgram (program (MkModel g v m))
      case r of
        Left e => putStrLn ("端末を開けませんでした: " ++ show e)
        Right _ => putStrLn "迷宮を後にした。"

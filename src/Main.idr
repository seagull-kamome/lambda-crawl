module Main

import LambdaCrawl.App.Draw
import LambdaCrawl.App.Model
import LambdaCrawl.App.Program
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Level
import LambdaCrawl.Core.Maps
import LambdaCrawl.Render.Automap
import LambdaCrawl.Render.Raster
import System.Posix.Errno
import TermUI.Canvas
import TermUI.Len
import TermUI.Program

%default covering

main : IO ()
main =
  case parseLevel "地下1階" floor1 of
    Left err => putStrLn err
    Right lv => do
      let g = newGame lv floor1Start
      v <- newCanvas (cast viewW) (cast (viewH `div` 2))
      m <- newCanvas (cast mapCols) (cast mapRows)
      drawAll v m g
      r <- runProgram (program (MkModel g v m))
      case r of
        Left e => putStrLn ("端末を開けませんでした: " ++ show e)
        Right _ => putStrLn "迷宮を後にした。"

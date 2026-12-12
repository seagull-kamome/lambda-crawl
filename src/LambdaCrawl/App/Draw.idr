||| The only module that writes into a `TermUI.Canvas`.
|||
||| The canvases are IO-mutable, so `update` redraws them through a
||| `Perform` command and `view` only places them.
module LambdaCrawl.App.Draw

import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.View
import LambdaCrawl.Render.Automap
import LambdaCrawl.Render.Raster
import LambdaCrawl.Render.Sprite
import LambdaCrawl.Render.Theme
import TermUI.Canvas
import TermUI.Len
import TermUI.Style

%default covering

export
drawView : Canvas -> Game -> IO ()
drawView c g =
  let pic = map (\b => sprite b.kind) (inBattle g)
      bands = viewBands viewDepth (currentLevel g) g.pos g.facing
  in for_ (indexed (pairRows (pixelRowsWith bands pic))) $ \(y, row) =>
    for_ (indexed row) $ \(x, (top, bottom)) =>
      putCell c (cast x) (cast y) '▀' (MkStyle (surfaceColor top) (surfaceColor bottom) 0 0)

roleStyle : MapRole -> Style
roleStyle MapWall = fgColor (RGB 150 140 120) plain
roleStyle MapDoor = fgColor (RGB 200 130 60) plain
roleStyle MapLock = withAttr Bold (fgColor (RGB 150 170 200) plain)
roleStyle MapFeature = withAttr Bold (fgColor (RGB 120 200 255) plain)
roleStyle MapTrap = withAttr Bold (fgColor (RGB 230 80 80) plain)
roleStyle MapFloor = fgColor (RGB 80 80 80) plain
roleStyle MapPlayer = withAttr Bold (fgColor (RGB 255 220 90) plain)

export
drawAutomap : Canvas -> Game -> IO ()
drawAutomap c g = do
  clear c plain
  for_ (automap g) $ \(x, y, ch, role) => putCell c (cast x) (cast y) ch (roleStyle role)

export
drawAll : Canvas -> Canvas -> Game -> IO ()
drawAll v m g = drawView v g >> drawAutomap m g

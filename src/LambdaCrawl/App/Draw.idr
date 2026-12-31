||| The only module that writes into a `TermUI.Canvas`.
|||
||| The canvases are IO-mutable, so `update` redraws them through a
||| `Perform` command and `view` only places them.
module LambdaCrawl.App.Draw

import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Level
import Data.List
import Data.Maybe
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.View
import LambdaCrawl.Render.Automap
import LambdaCrawl.Render.Flash
import LambdaCrawl.Render.Raster
import LambdaCrawl.Render.Sprite
import LambdaCrawl.Render.Theme
import TermUI.Canvas
import TermUI.Len
import TermUI.Style

%default covering

||| 0 to 3 clockwise from north.
headingOf : Dir -> Int
headingOf North = 0
headingOf East = 1
headingOf South = 2
headingOf West = 3

||| How the view is lit here and now.
lighting : Game -> Lighting
lighting g = { parity := (g.pos.x + g.pos.y) `mod` 2, heading := headingOf g.facing }
                (siteLight (if underSky g then phaseOf g.clock else Day)
                           (case placeOf g.dungeon g.floor of
                              Depth s _ => Just s
                              _ => Nothing))

||| The view drawn on `c`, which is `sz.w` x `sz.h / 2` cells.  The
||| colours of surfaces are taken at the base pixel each pixel falls on,
||| so the sky, its clouds and the speckles keep their places at any size;
||| the dither and the shadows go by the pixel itself.
export
drawView : ColorMode -> ViewSize -> Canvas -> Game -> Maybe Flash -> IO ()
drawView cm sz c g fl =
  let kinds = maybe [] (\b => standingKinds b.groups) (inBattle g)
      pics = battleLayoutIn sz (map (outlined . sprite) kinds)
      shadows = mapMaybe shadowOf pics
      lit = case fl of
              Just (Struck k rgb) => map (\p => (p, rgb)) (map snd (filter ((== k) . fst) (zip kinds pics)))
              _ => []
      lv = currentLevel g
      bands = viewBands viewDepth lv g.pos g.facing
      things = mapMaybe (\(d, f) => map (\(pct, pic) => standingAt sz (not (isOutdoor lv)) pct d pic) (propPicture f)) (propsAhead viewDepth lv g.pos g.facing)
      gates = [p | ((f, p), _) <- g.dungeon.links, f == g.floor]
      trees = map (\(d, side) => maybe (standingAt sz False 90 d treePicture) (\left => besideAt sz left d treePicture) side)
                  (treesAhead viewDepth gates lv g.pos g.facing)
      props = sortBy (\a, b => compare a.dist b.dist) (things ++ trees)
      -- the dark hides the corridor, not the monsters met in it
      dark = maybe (inDarkness g) (const False) (inBattle g)
      lt = lighting g
  in for_ (indexed (pairRows (pixelRowsScene sz bands props pics))) $ \(y, row) =>
    for_ (indexed row) $ \(x, (top, bottom)) =>
      putCell c (cast x) (cast y) '▀' (MkStyle (at dark lt shadows lit x (2 * y) top) (at dark lt shadows lit x (2 * y + 1) bottom) 0 0)
  where
    -- the shadows fall on the floor and walls, never on a monster
    colorAt : Lighting -> List Shadow -> List (Placed, (Int, Int, Int)) -> Int -> Int -> Surface -> Color
    colorAt lt ss lit x y s@(Paint p) =
      case filter (\(q, _) => isJust (placedAt q x y)) lit of
        ((_, rgb) :: _) => flashColor rgb p
        [] => surfaceColorAt lt (baseX sz x) (baseY sz y) s
    colorAt lt ss lit x y s =
      let c = surfaceColorAt lt (baseX sz x) (baseY sz y) s
      in if inShadow ss x y then darken 40 c else c

    -- a monster's palette colours are flat: dots would only blur its shape
    pixel : Lighting -> List Shadow -> List (Placed, (Int, Int, Int)) -> Int -> Int -> Surface -> Color
    pixel lt ss lit x y s@(Paint _) = adapt cm (colorAt lt ss lit x y s)
    pixel lt ss lit x y s = adaptAt cm x y (colorAt lt ss lit x y s)

    at : Bool -> Lighting -> List Shadow -> List (Placed, (Int, Int, Int)) -> Int -> Int -> Surface -> Color
    at dark lt ss lit x y s = case frameAtIn sz x y of
      Just f => adapt cm f
      Nothing => if dark then adapt cm black else pixel lt ss lit x y s

    black : Color
    black = RGB 0 0 0

roleStyle : MapRole -> Style
roleStyle MapWall = fgColor (RGB 150 140 120) plain
roleStyle MapDoor = fgColor (RGB 200 130 60) plain
roleStyle MapLock = withAttr Bold (fgColor (RGB 150 170 200) plain)
roleStyle MapFeature = withAttr Bold (fgColor (RGB 120 200 255) plain)
roleStyle MapTrap = withAttr Bold (fgColor (RGB 230 80 80) plain)
roleStyle MapFloor = fgColor (RGB 80 80 80) plain
roleStyle MapPlayer = withAttr Bold (fgColor (RGB 255 220 90) plain)

export
drawAutomap : ColorMode -> Int -> Canvas -> Game -> IO ()
drawAutomap cm rows c g = do
  clear c plain
  for_ (automapIn rows g) $ \(x, y, ch, role) => putCell c (cast x) (cast y) ch (adaptStyle cm (roleStyle role))

export
drawAll : ColorMode -> ViewSize -> Int -> Canvas -> Canvas -> Game -> Maybe Flash -> IO ()
drawAll cm sz rows v m g fl = drawView cm sz v g fl >> drawAutomap cm rows m g

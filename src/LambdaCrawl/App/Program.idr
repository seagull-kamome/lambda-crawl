||| `update`, `view` and `subs` for `TermUI.Program`.
module LambdaCrawl.App.Program

import Data.List
import LambdaCrawl.App.Draw
import LambdaCrawl.App.Model
import LambdaCrawl.App.Text
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level
import LambdaCrawl.Render.Automap
import LambdaCrawl.Render.Raster
import TermUI.Input
import TermUI.Len
import TermUI.Node
import TermUI.Program
import TermUI.Style

%default covering

redraw : Model -> Cmd Msg
redraw m = Perform (drawAll m.view m.automap m.game >> pure Redrawn)

export
update : Msg -> Model -> (Model, Cmd Msg)
update (Act c) m = let m' = { game $= step c } m in (m', redraw m')
update Redrawn m = (m, NoCmd)
update Exit m = (m, Quit)

||| The newest `n` notes, oldest first, padded with blank lines so the
||| layout does not jump.
logLines : Nat -> List Note -> List String
logLines n notes =
  let shown = reverse (take n notes)
  in replicate (n `minus` length shown) "" ++ map noteText shown

status : Game -> List String
status g =
  [ g.level.name
  , "位置 " ++ show g.pos.x ++ "," ++ show g.pos.y ++ "  " ++ dirName g.facing ++ "向き"
  , "歩数 " ++ show g.steps
  ]

export
view : Model -> Node Msg
view m =
  column []
    [ row [gap 1]
        [ box [width (Cells (cast viewW)), height (Cells (cast (viewH `div` 2)))] [canvas m.view]
        , column []
            ([box [width (Cells (cast mapCols)), height (Cells (cast mapRows))] [canvas m.automap]]
             ++ map text (status m.game))
        ]
    , column [] (map text (logLines 3 m.game.notes))
    , styled (fgColor (RGB 140 140 140) plain) keyGuide
    ]

keyMsg : Input -> Maybe Msg
keyMsg (Press KUp _) = Just (Act Forward)
keyMsg (Press KDown _) = Just (Act Backward)
keyMsg (Press KLeft _) = Just (Act TurnLeft)
keyMsg (Press KRight _) = Just (Act TurnRight)
keyMsg (Press KEscape _) = Just Exit
keyMsg (Press (KChar c) mods) =
  if mods.ctrl
     then if c == 'c' then Just Exit else Nothing
     else case c of
            'w' => Just (Act Forward)
            '8' => Just (Act Forward)
            's' => Just (Act Backward)
            '2' => Just (Act Backward)
            '5' => Just (Act Backward)
            'a' => Just (Act TurnLeft)
            '7' => Just (Act TurnLeft)
            'd' => Just (Act TurnRight)
            '9' => Just (Act TurnRight)
            'q' => Just (Act StrafeLeft)
            '4' => Just (Act StrafeLeft)
            'e' => Just (Act StrafeRight)
            '6' => Just (Act StrafeRight)
            _ => Nothing
keyMsg _ = Nothing

export
subs : Model -> List (Sub Msg)
subs _ = [OnInput keyMsg]

export
program : Model -> Program Model Msg
program m = MkProgram (m, NoCmd) update view subs

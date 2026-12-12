||| `update`, `view` and `subs` for `TermUI.Program`.
|||
||| The screen is 80 x 24: the 48 x 20 view on the left, a 31-column panel
||| beside it (11 rows of automap or battle log, 3 status rows, 6 party
||| rows), and 4 rows of messages and key help below.
module LambdaCrawl.App.Program

import Data.List
import Data.String
import LambdaCrawl.App.Draw
import LambdaCrawl.App.Model
import LambdaCrawl.App.Text
import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Party
import LambdaCrawl.Render.Automap
import LambdaCrawl.Render.Raster
import TermUI.Input
import TermUI.Len
import TermUI.Node
import TermUI.Program
import TermUI.Style
import TermUI.Width

%default covering

panelW : Int
panelW = 31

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
  let shown = reverse (List.take n notes)
  in replicate (n `minus` length shown) "" ++ map noteText shown

padTo : Int -> String -> String
padTo w s = s ++ replicate (cast (max 0 (w - cast (stringWidth s)))) ' '

dim : Style
dim = fgColor (RGB 120 120 120) plain

line : String -> Node Msg
line = truncated plain

memberLine : Maybe Nat -> (Nat, Character) -> Node Msg
memberLine current (i, c) =
  let hp = if alive c then "HP" ++ show c.hp ++ "/" ++ show c.maxHp else "死亡"
      sp = if casts c.cls then " SP" ++ show c.sp else ""
      txt = show (S i) ++ " " ++ padTo 7 c.name ++ className c.cls ++ " L"
            ++ show c.level ++ " " ++ hp ++ sp
      st = if current == Just i then withAttr Bold (fgColor (RGB 255 220 90) plain)
           else if alive c then plain else dim
  in truncated st txt

numbered : List a -> List (Nat, a)
numbered = go 0
  where
    go : Nat -> List a -> List (Nat, a)
    go _ [] = []
    go i (x :: xs) = (i, x) :: go (S i) xs

status : Game -> List String
status g =
  [ floorName g.floor ++ "  位置 " ++ show g.pos.x ++ "," ++ show g.pos.y
  , dirName g.facing ++ "向き  歩数 " ++ show g.steps
  , show g.gold ++ " G" ++ inventoryText g.inventory
  ]

||| The notes of the current battle: everything up to and including the
||| encounter, newest first.
sinceEncounter : List Note -> List Note
sinceEncounter [] = []
sinceEncounter (n@(Encounter _ _) :: _) = [n]
sinceEncounter (n :: rest) = n :: sinceEncounter rest

topPanel : Model -> Node Msg
topPanel m =
  case inBattle m.game of
    Nothing => box [width (Cells (cast mapCols)), height (Cells (cast mapRows))] [canvas m.automap]
    Just b =>
      column [height (Cells (cast mapRows))]
        (styled (withAttr Bold plain)
           (monsterName b.kind ++ " ×" ++ show (length (livingFoes b.foes))
            ++ "  第" ++ show b.round ++ "ラウンド")
         :: map line (logLines (cast mapRows `minus` 1) (sinceEncounter m.game.notes)))

chooserOf : Game -> Maybe Nat
chooserOf g = inBattle g >>= chooser g.party

orderLine : Game -> Battle -> String
orderLine g b =
  unwords (zipWith (\i, o => maybe "?" (.name) (memberAt i g.party) ++ ":" ++ orderName o)
                   (livingIndices g.party) b.orders)

battleGuide : Game -> Nat -> List (Node Msg)
battleGuide g i =
  let who = maybe "?" (.name) (memberAt i g.party)
      key : Order -> String -> String -> Node Msg
      key o k label = styled (if canOrder g.party i o then plain else dim) (k ++ " " ++ label ++ "  ")
  in [ text (who ++ " の行動は？")
     , row [] [ key Fight "f" "戦う", key Parry "p" "防御", key Cast "c" "呪文"
              , styled plain "r 逃げる  ", styled dim "BS 取消  Esc 終了" ]
     ]

bottom : Model -> List (Node Msg)
bottom m =
  let g = m.game in
  case g.mode of
    Fighting b =>
      [ line (orderLine g b), text "" ]
      ++ maybe [text "", text ""] (battleGuide g) (chooser g.party b)
    Defeated => map line (logLines 3 g.notes) ++ [styled dim defeatGuide]
    Triumph => map line (logLines 3 g.notes) ++ [styled dim defeatGuide]
    Exploring => map line (logLines 3 g.notes) ++ [styled dim exploreGuide]

export
view : Model -> Node Msg
view m =
  column []
    [ row [gap 1]
        [ box [width (Cells (cast viewW)), height (Cells (cast (viewH `div` 2)))] [canvas m.view]
        , column [width (Cells (cast panelW))]
            ([topPanel m] ++ map line (status m.game)
             ++ map (memberLine (chooserOf m.game)) (numbered m.game.party))
        ]
    , column [] (bottom m)
    ]

isCtrlC : Input -> Bool
isCtrlC (Press (KChar 'c') mods) = mods.ctrl
isCtrlC _ = False

exploreKey : Input -> Maybe Command
exploreKey (Press KEnter _) = Just Interact
exploreKey (Press KUp _) = Just Forward
exploreKey (Press KDown _) = Just Backward
exploreKey (Press KLeft _) = Just TurnLeft
exploreKey (Press KRight _) = Just TurnRight
exploreKey (Press (KChar c) _) =
  case c of
    'w' => Just Forward
    '8' => Just Forward
    's' => Just Backward
    '2' => Just Backward
    '5' => Just Backward
    'a' => Just TurnLeft
    '7' => Just TurnLeft
    'd' => Just TurnRight
    '9' => Just TurnRight
    'q' => Just StrafeLeft
    '4' => Just StrafeLeft
    'e' => Just StrafeRight
    '6' => Just StrafeRight
    'r' => Just Rest
    'x' => Just Interact
    'u' => Just UsePotion
    _ => Nothing
exploreKey _ = Nothing

battleKey : Input -> Maybe Command
battleKey (Press KBackspace _) = Just Undo
battleKey (Press (KChar 'f') _) = Just (Give Fight)
battleKey (Press (KChar 'p') _) = Just (Give Parry)
battleKey (Press (KChar 'c') _) = Just (Give Cast)
battleKey (Press (KChar 'r') _) = Just Run
battleKey _ = Nothing

defeatKey : Input -> Maybe Command
defeatKey (Press (KChar 'n') _) = Just Restart
defeatKey _ = Nothing

keyMsg : Mode -> Input -> Maybe Msg
keyMsg _ (Press KEscape _) = Just Exit
keyMsg mode i =
  if isCtrlC i then Just Exit else
  map Act (case mode of
             Exploring => exploreKey i
             Fighting _ => battleKey i
             _ => defeatKey i)

export
subs : Model -> List (Sub Msg)
subs m = [OnInput (keyMsg m.game.mode)]

export
program : Model -> Program Model Msg
program m = MkProgram (m, NoCmd) update view subs

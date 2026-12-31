||| `update`, `view` and `subs` for `TermUI.Program`.
|||
||| The screen is 80 x 24: the 48 x 20 view on the left, a 31-column panel
||| beside it (11 rows of automap or battle log, 3 status rows, 6 party
||| rows), and 4 rows of messages and key help below.
module LambdaCrawl.App.Program

import Data.List
import Data.Maybe
import Data.String
import LambdaCrawl.App.Config
import LambdaCrawl.App.Label
import LambdaCrawl.App.Lang
import LambdaCrawl.App.Draw
import LambdaCrawl.App.Menu
import LambdaCrawl.App.Model
import LambdaCrawl.App.Text
import TermUI.Canvas
import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Casino
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Level
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Party
import LambdaCrawl.Core.Rng
import LambdaCrawl.Core.Save
import LambdaCrawl.Core.Spell
import LambdaCrawl.Render.Automap
import LambdaCrawl.Render.Flash
import LambdaCrawl.Render.Raster
import LambdaCrawl.Render.Theme
import TermUI.Canvas
import TermUI.Input
import TermUI.Len
import TermUI.Node
import TermUI.Program
import TermUI.Style
import TermUI.Width

%default covering

panelW : Int
panelW = 31

||| The flash showing now, if any.
flashNow : Model -> Maybe Flash
flashNow m = if m.flashing then flashOf (drop m.hidden m.game.notes) else Nothing

||| Whether the flash showing now lights up monsters in the view (a
||| member's row is drawn with the panel, without the canvases).
inView : Model -> Bool
inView m = case flashNow m of
  Just (Struck _ _) => True
  _ => False

||| Redraw the canvases and, outside battle, save the game.
redraw : Model -> Cmd Msg
redraw m = Perform $ do
  drawAll m.colorMode (viewSizeOf m) (topRows m) m.view m.automap m.game (flashNow m)
  case m.game.mode of
    Fighting _ => pure Redrawn
    _ => either Failed (const Redrawn) <$> writeAtomic m.savePath (saveText m.game)

modeTag : Mode -> Nat
modeTag Exploring = 0
modeTag (Fighting _) = 1
modeTag Defeated = 2
modeTag Triumph = 3
modeTag Raided = 4

||| Run a command; a menu does not survive a change of mode, such as a
||| battle being won.
||| The pause between the notes of a battle round, in milliseconds.
revealDelay : Nat
revealDelay = 300

||| How long a blow lights up its target, in milliseconds.
flashDelay : Nat
flashDelay = 120

||| Redraw the canvases only, as a flash comes and goes.
repaint : Model -> Cmd Msg
repaint m = Perform (drawAll m.colorMode (viewSizeOf m) (topRows m) m.view m.automap m.game (flashNow m) >> pure Redrawn)

||| Light up what the newest note shown strikes, with the command that
||| ends the flash.
lightUp : Model -> (Model, List (Cmd Msg))
lightUp m =
  case flashOf (drop m.hidden m.game.notes) of
    Nothing => ({ flashing := False } m, [])
    Just _ => let m' : Model = { flashing := True, flashNo $= S } m in (m', [After flashDelay (Unflash m'.flashNo)])

act : Command -> Model -> (Model, Cmd Msg)
act c m =
  let g = step c m.game
      menu = if modeTag g.mode == modeTag m.game.mode then m.menu else NoMenu
      new = g.told `minus` m.game.told
      fought = modeTag m.game.mode == 1
      -- A battle round is told a line at a time: the first now, the rest later.
      hide = if fought && new > 1 then new `minus` 1 else 0
      m0 = { game := g, menu := menu, hidden := hide, batch $= S, flashing := False } m
      (m', flash) = if fought && new > 0 then lightUp m0 else (m0, [])
  in (m', Batch ([redraw m'] ++ flash ++ (if hide > 0 then [After revealDelay (Reveal m'.batch)] else [])))

||| Change the language and write the settings.
toggleLang : Model -> (Model, Cmd Msg)
toggleLang m =
  let l = nextLang m.lang
      s = setLang l m.settings
      m' : Model = { settings := s, text := catalog l, lang := l } m
  in (m', Perform (map (either Failed (const Redrawn)) (writeSettings m.configPath s)))

||| Switch between TrueColor and 256 colours, redraw, and write the settings.
toggleColor : Model -> (Model, Cmd Msg)
toggleColor m =
  let cm = if m.colorMode == TrueColor then Ansi256 else TrueColor
      s = setColor (Just cm) m.settings
      m' : Model = { settings := s, colorMode := cm } m
  in (m', Perform $ do
        drawAll cm (viewSizeOf m') (topRows m') m'.view m'.automap m'.game Nothing
        either Failed (const Redrawn) <$> writeSettings m.configPath s)

||| New canvases for a terminal of `cols` x `rows`, drawn.
resize : Int -> Int -> Model -> Cmd Msg
resize cols rows m = Perform $ do
  let (sz, top) = screenFor cols rows
  v <- newCanvas (cast sz.w) (cast (sz.h `div` 2))
  a <- newCanvas (cast mapCols) (cast top)
  drawAll m.colorMode sz top v a m.game (flashNow m)
  pure (Canvases v a)

update' : Msg -> Model -> (Model, Cmd Msg)
update' (Act c) m = act c m
update' Redrawn m = (m, NoCmd)
update' Exit m = (m, Quit)
update' (Failed e) m = ({ alert := Just (m.text.writeFailed e) } m, NoCmd)
update' (Open menu) m = ({ menu := menu } m, NoCmd)
update' Close m = ({ menu := NoMenu } m, NoCmd)
update' Back m = ({ menu $= back m.game } m, NoCmd)
update' (TypeChar c) m = ({ menu $= typeChar fits c } m, NoCmd)
  where
    -- A longer name is cut in the party panel, not refused.
    fits : String -> Bool
    fits s = cast (stringWidth s) <= nameLimit && all (\c => c /= '|' && ord c >= 32 && (ord c < 127 || ord c > 159)) (unpack s)
update' Erase m = ({ menu $= erase } m, NoCmd)
update' (Reveal n) m =
  if n /= m.batch || m.hidden == 0 then (m, NoCmd) else
  let (m', flash) = lightUp ({ hidden $= (`minus` 1) } m)
  in (m', Batch ((if inView m || inView m' then [repaint m'] else []) ++ flash
                 ++ (if m'.hidden > 0 then [After revealDelay (Reveal n)] else [])))
update' (Unflash n) m =
  if n /= m.flashNo || not m.flashing then (m, NoCmd) else
  let m' : Model = { flashing := False } m in (m', if inView m then repaint m' else NoCmd)
update' Skip m =
  let m' : Model = { hidden := 0, batch $= S, flashing := False } m
  in (m', if inView m then repaint m' else NoCmd)
update' (Scroll d) m = ({ menu $= scroll d (length m.game.notes) } m, NoCmd)
update' (Pick n) m =
  let (action, menu) = pick m.game m.menu n
      m' : Model = { menu := menu } m
  in case action of
       Nothing => (m', NoCmd)
       Just (Core c) => act c m'
       Just ToggleLang => toggleLang m'
       Just ToggleColor => toggleColor m'
update' (Resized c r) m =
  let m' : Model = { cols := c, rows := r } m
  in if fst (screenFor c r) == viewSizeOf m && snd (screenFor c r) == topRows m
       then (m', NoCmd) else (m', resize c r m')
update' (Canvases v a) m =
  -- Canvases made for a size the terminal has since left are dropped.
  let (sz, top) = screenFor m.cols m.rows
  in if MkViewSize (lenInt v.canvasWidth) (2 * lenInt v.canvasHeight) == sz && lenInt a.canvasHeight == top
       then ({ view := v, automap := a } m, NoCmd) else (m, NoCmd)

||| A key press clears the alert.
export
update : Msg -> Model -> (Model, Cmd Msg)
update (Resized c r) m = update' (Resized c r) m
update (Canvases v a) m = update' (Canvases v a) m
update Redrawn m = update' Redrawn m
update (Reveal n) m = update' (Reveal n) m
update (Unflash n) m = update' (Unflash n) m
update (Failed e) m = update' (Failed e) m
update msg m = update' msg ({ alert := Nothing } m)

||| Outside battle the menus belong to the camp.
camping : Game -> Bool
camping g = case g.mode of
  Exploring => True
  _ => False

parameters (t : Catalog) (cm : ColorMode)
  padTo : Int -> String -> String
  padTo w s = s ++ replicate (cast (max 0 (w - cast (stringWidth s)))) ' '

  dim : Style
  dim = fgColor (adapt cm (RGB 120 120 120)) plain

  ||| The HP bar behind a member's name: green, then yellow at half, red at
  ||| a quarter, all dark enough for the name to read on it.
  barRGB : Nat -> Color
  barRGB 0 = RGB 20 95 30
  barRGB 1 = RGB 100 84 24
  barRGB _ = RGB 116 34 30

  ||| The line between the view and the panel.
  rule : Style
  rule = fgColor (adapt cm (RGB 72 68 62)) plain

  line : String -> Node Msg
  line = truncated plain

  ||| The colour of a kind of news in the log.
  toneStyle : Tone -> Style
  toneStyle Plain = plain
  toneStyle Harm = fgColor (adapt cm (RGB 235 80 64)) plain
  toneStyle Strike = fgColor (adapt cm (RGB 255 236 110)) plain
  toneStyle Boon = fgColor (adapt cm (RGB 110 210 120)) plain
  toneStyle Glory = withAttr Bold (fgColor (adapt cm (RGB 240 178 50)) plain)
  toneStyle Quiet = dim

  noteLine : Note -> Node Msg
  noteLine n = truncated (toneStyle (noteTone n)) (t.noteText n)

  ||| The newest `n` notes, oldest first, padded with blank lines so the
  ||| layout does not jump.
  logLines : Nat -> List Note -> List (Node Msg)
  logLines n notes =
    let shown = reverse (List.take n notes)
    in replicate (n `minus` length shown) (line "") ++ map noteLine shown

  ||| The newest notes, each wrapped to the panel's width, filling `n`
||| rows: oldest first and padded with blank lines so the layout does not
||| jump.  When the oldest note does not fit whole, its first lines go.
  wrappedLog : Nat -> List Note -> List (Node Msg)
  wrappedLog n notes =
    let rowsOf : Note -> List (Tone, String)
        rowsOf note = reverse (map (\l => (noteTone note, l)) (wrapCells panelW (t.noteText note)))
        shown = reverse (List.take n (concatMap rowsOf notes))
    in replicate (n `minus` length shown) (line "")
       ++ map (\(tone, l) => truncated (toneStyle tone) l) shown

  statusMarks : Character -> String
  statusMarks c = (if c.poisoned then t.poisonMark else "") ++ (if c.paralyzed then t.paralysisMark else "")
                  ++ (if c.asleep then t.label SleepMark else "") ++ (if c.silenced then t.label SilenceMark else "")
                  ++ (if c.stoned then t.label StoneMark else "")

  ||| The colour of the HP of a living member: plain, yellow, then red.
  hpStyle : Style -> Character -> Style
  hpStyle base c = case hpLevel c.hp c.maxHp of
    0 => base
    1 => fgColor (adapt cm (RGB 235 200 60)) base
    _ => fgColor (adapt cm (RGB 235 80 64)) base

  ||| A member's row after the name: class and level, the HP (or the word
  ||| for the fallen), then the marks and the SP.
  afterName : Character -> (String, String, String)
  afterName c =
    ( " " ++ t.className c.cls ++ " L" ++ show c.level ++ " "
    , if alive c then show c.hp ++ "/" ++ show c.maxHp else t.dead
    , if alive c then statusMarks c ++ (if casts c then " SP" ++ show c.sp else "") else "" )

  ||| The columns the names get in the panel, after the one-digit number.
  nameCols : List Character -> Int
  nameCols cs = nameColumns (panelW - 1) (map (\c => let (a, h, r) = afterName c in cast (stringWidth (a ++ h ++ r))) cs)

  ||| A member's row: the number, the name on its HP bar (`w` columns, cut
  ||| with "…" if longer), class, level, the HP in a colour of its own.
  memberLine : Int -> Maybe Nat -> Maybe String -> (Nat, Character) -> Node Msg
  memberLine w current hurt (i, c) =
    let st0 = if current == Just i then withAttr Bold (fgColor (adapt cm (RGB 255 220 90)) plain)
              else if canAct c then plain else dim
        hurtNow = hurt == Just c.name
        st = if hurtNow then bgColor (adapt cm (RGB 150 32 32)) st0 else st0
        num = show (S i)
        name = padTo w (fitName w c.name)
        (after, hp, rest) = afterName c
        whole = num ++ name ++ after ++ hp ++ rest
        (filled, empty) = splitCols (hpBar w c.hp c.maxHp) name
        -- the flash of a blow outshines the bar
        barSt = if hurtNow then st else bgColor (adapt cm (barRGB (hpLevel c.hp c.maxHp))) st
    in if not (alive c) then truncated st whole else
       -- A row too wide for the panel would wrap; it is cut, uncoloured.
       if cast (stringWidth whole) > panelW then truncated st whole else
       row [] [styled st num, styled barSt filled, styled st empty, styled st after, styled (hpStyle st c) hp, styled st rest]

  numbered : List a -> List (Nat, a)
  numbered = go 0
    where
      go : Nat -> List a -> List (Nat, a)
      go _ [] = []
      go i (x :: xs) = (i, x) :: go (S i) xs

  status : Game -> List String
  status g =
    [ t.place (placeOf g.dungeon g.floor) g.pos.x g.pos.y
    , t.heading g.facing g.steps g.day g.clock
    , show g.gold ++ " G" ++ t.inventoryText g.inventory
    ]

  ||| The notes of the current battle: everything up to and including the
  ||| encounter, newest first.
  sinceEncounter : List Note -> List Note
  sinceEncounter [] = []
  sinceEncounter (n@(Encounter _) :: _) = [n]
  sinceEncounter (n :: rest) = n :: sinceEncounter rest

  ||| One row per group still standing, numbered as the group menu numbers them.
  groupRows : Battle -> List (Node Msg)
  groupRows b =
    zipWith (\n, j => case getAt j b.groups of
                        Just gr => let up = livingFoes gr.hp
                                   in line (t.groupLine n gr.kind (length up) (length (filter (`elem` gr.asleep) up)))
                        Nothing => text "")
            [1 .. length (livingGroups b.groups)] (livingGroups b.groups)

  topPanel : Model -> Node Msg
  topPanel m =
    case inBattle m.game of
      Nothing => case m.game.mode of
        Triumph => column [width (Cells (cast mapCols)), height (Cells m.automap.canvasHeight)]
                     (map (\n => text (t.label (EpilogueLine n))) [0 .. 10])
        _ => box [width (Cells (cast mapCols)), height (Cells m.automap.canvasHeight)] [canvas m.automap]
      Just b =>
        column [height (Cells m.automap.canvasHeight)]
          (styled (withAttr Bold plain) (t.roundTitle b.round)
           :: groupRows b
           ++ (wrappedLog (cast (topRows m) `minus` (1 + length (livingGroups b.groups))) (sinceEncounter (drop m.hidden m.game.notes))))

  ||| Whether member `i` may cast anything now.
  canCast : Game -> Nat -> Bool
  canCast g i = any (\s => canOrder g.party i (Cast s (Just i))) (spellsFor g i)

  chooserOf : Game -> Maybe Nat
  chooserOf g = inBattle g >>= chooser g.party

  ||| The orders given so far, wrapped onto two rows of the screen.
  orderLines : Game -> Battle -> List String
  orderLines g b =
    take 2 (wrapWords 80 (zipWith (\i, o => maybe "?" (.name) (memberAt i g.party) ++ ":" ++ t.orderName o)
                                  (orderIndices g.party) b.orders))

  battleGuide : Game -> Nat -> List (Node Msg)
  battleGuide g i =
    let who = maybe "?" (.name) (memberAt i g.party)
        key : Order -> String -> Node Msg
        key o label = styled (if canOrder g.party i o then plain else dim) (label ++ "  ")
    in [ text (t.asksOrder who)
       , row [] [ key (Fight 0) t.fightKey, key Parry t.parryKey, styled (if canCast g i then plain else dim) (t.castKey ++ "  ")
                , styled (if null (battleStock g) then dim else plain) (t.label ItemKey ++ "  ")
                , styled plain (t.runKey ++ "  "), styled dim t.battleHelp ]
       ]

  bottomRows : Model -> List (Node Msg)
  bottomRows m =
    let g = m.game in
    case g.mode of
      Fighting b =>
        map line (take 2 (orderLines g b ++ ["", ""]))
        ++ maybe [text "", text ""] (battleGuide g) (chooser g.party b)
      Defeated => logLines 3 (drop m.hidden g.notes) ++ [styled dim t.defeatGuide]
      Triumph => logLines 3 (drop m.hidden g.notes) ++ [styled dim t.defeatGuide]
      Raided => logLines 3 (drop m.hidden g.notes) ++ [styled dim (t.label RaidGuide)]
      Exploring => logLines 3 (drop m.hidden g.notes) ++ [styled dim t.exploreGuide]

  ||| The four rows below; an alert takes the place of the last one.
  bottom : Model -> List (Node Msg)
  bottom m =
    let rows = bottomRows m
    in maybe rows (\a => take 3 rows ++ [truncated (fgColor (adapt cm (RGB 255 110 90)) plain) a]) m.alert

  ||| A numbered entry of a menu, dim when it cannot be chosen.
  entry : Nat -> Bool -> String -> Node Msg
  entry n ok s = truncated (if ok then plain else dim) (pickKey n ++ " " ++ s)

  ||| The stakes, those above the gold on hand greyed out.
  stakeEntries : Game -> List (Node Msg)
  stakeEntries g = map (\(n, s) => entry n (s <= g.gold) (t.label (StakeEntry s))) (numbered stakes)

  memberEntries : (Character -> Bool) -> (Character -> String) -> Game -> List (Node Msg)
  memberEntries ok detail g =
    map (\(i, c) => entry i (ok c) (padTo (nameLimit + 1) c.name ++ t.className c.cls ++ " " ++ detail c)) (numbered g.party)

  hpText : Character -> String
  hpText c = if alive c then "HP" ++ show c.hp ++ "/" ++ show c.maxHp else t.dead

  gearText : Character -> String
  gearText c = maybe "-" t.gearName c.wielded ++ " / " ++ maybe "-" t.gearName c.worn

  ||| The title and entries of the open menu.
  diceText : Dice -> String
  diceText d =
    show d.count ++ "d" ++ show d.sides
    ++ (if d.bonus > 0 then "+" ++ show d.bonus else if d.bonus < 0 then show d.bonus else "")

  ||| The groups still standing, numbered, to throw or cast at.
  groupEntries : Game -> List (Node Msg)
  groupEntries g =
    maybe [] (\b => zipWith (\n, j => case getAt j b.groups of
                                      Just gr => entry n True (t.monsterName gr.kind ++ " ×" ++ show (length (livingFoes gr.hp)))
                                      Nothing => text "")
                           [0 .. length (groupsStanding g)] (groupsStanding g))
          (inBattle g)

  ||| A page of the monster book: the tallies, then the kinds from number
  ||| `first` of `allMonsters` in two columns, then the way to the other page.
  bookLines : Game -> Nat -> List MonsterKind -> String -> (String, List (Node Msg))
  bookLines g first kinds turn =
    let cells = map bookCell (numbered kinds) ++ [text (padTo 24 (pickKey (length kinds) ++ " " ++ turn))]
        half = cast {to = Nat} ((cast {to = Int} (length cells) + 1) `div` 2)
    in ( t.label (BookTitle (length g.bestiary) (length allMonsters))
       , [ truncated plain (t.label (TallyDays g.day g.steps))
         , truncated plain (t.label (TallyFights g.tally.battles g.tally.wins g.tally.fled))
         , truncated plain (t.label (TallySlain g.tally.slain g.tally.fallen g.tally.wipes g.tally.goldWon))
         , text "" ]
         ++ zipWith (\a, b => row [] [a, b]) (take half cells) (drop half cells ++ [text ""]) )
    where
      -- a kind never met keeps its name hidden and cannot be opened
      bookCell : (Nat, MonsterKind) -> Node Msg
      bookCell (i, k) =
        let (met, slain) = seenOf k g.bestiary
        in if met == 0 then styled dim (padTo 24 (pickKey i ++ " " ++ t.label BookUnknown))
           else text (padTo 24 (pickKey i ++ " " ++ padTo 14 (t.monsterName k) ++ show slain))

  menuLines : Game -> Menu -> (String, List (Node Msg))
  menuLines g NoMenu = ("", [])
  menuLines g InnMenu =
    (t.label (InnTitle g.gold), map (\(n, r) => entry n (g.gold >= innCost r g) (t.label (StayFor r (innCost r g))))
                                    (numbered allRooms))
  menuLines g ShopMenu =
    (t.shopTitle g.gold, [entry 0 True (t.label BuyEntry), entry 1 True (t.label SellEntry), entry 2 True (t.label AppraiseEntry)])
  menuLines g AppraiseMenu =
    ( t.label (AppraiseTitle g.gold)
    , case unknowns g.inventory of
        [] => [styled dim (t.label NothingToAppraise)]
        is => map (\(n, i) => let fee = maybe 0 appraiseFee (gearOf i)
                              in entry n (g.gold >= fee) (padTo 16 (t.itemName i) ++ show fee ++ " G")) (numbered is) )
  menuLines g BishopMenu =
    ( t.label BishopTitle
    , case unknowns g.inventory of
        [] => [styled dim (t.label NothingToAppraise)]
        is => map (\(n, i) => entry n True (t.itemName i)) (numbered is) )
  menuLines g BuyMenu =
    ( t.shopTitle g.gold
    , map (\(n, i) => entry n (g.gold >= itemPrice i) (padTo 16 (t.itemName i) ++ show (itemPrice i) ++ " G"))
          (numbered (shopStock (townHere g))) )
  menuLines g SellMenu =
    ( t.label (SellTitle g.gold)
    , case sellable g.inventory of
        [] => [styled dim (t.label NothingToSell)]
        is => map (\(n, i) => entry n True (padTo 16 (t.itemName i ++ " ×" ++ show (count i)) ++ show (sellPrice i) ++ " G"))
                  (numbered is) )
    where
      count : Item -> Nat
      count i = length (filter (== i) g.inventory)
  menuLines g TempleMenu =
    (t.label (TempleTitle g.gold), memberEntries needsCare careText g)
    where
      needsCare : Character -> Bool
      needsCare c = not (alive c) || c.stoned || c.poisoned || c.paralyzed || bewitched c

      careText : Character -> String
      careText c =
        if not (alive c) then t.dead ++ "  " ++ t.label (ReviveFor (reviveCost c))
        else if c.stoned then hpText c ++ statusMarks c ++ "  " ++ t.label (UnstoneFor unstoneCost)
        else if c.poisoned || c.paralyzed then hpText c ++ statusMarks c ++ "  " ++ t.label (TreatFor treatCost)
        else if bewitched c then hpText c ++ "  " ++ t.label (UncurseFor uncurseCost)
        else hpText c ++ "  " ++ t.label Healthy
  menuLines g ItemMenu =
    ( t.itemsTitle
    , (case stacks g.inventory of
         [] => [styled dim t.noItems]
         st => map (\(n, (i, k)) => entry n (usable i) (t.itemName i ++ " ×" ++ show k)) (numbered st)) )
    where
      usable : Item -> Bool
      usable Potion = True
      usable Antidote = True
      usable Herb = True
      usable ManaPotion = True
      usable Restorative = True
      usable Elixir = True
      usable ReturnScroll = True
      usable _ = False
  menuLines g CampMenu =
    ( t.label (CampTitle g.day)
    , [ entry 0 True (t.label CampItems), entry 1 True (t.label CampSpells), entry 2 True (t.label CampMembers)
      , entry 3 True (t.label OrderEntry), entry 4 True (t.label CampQuests), entry 5 True (t.label CampBook)
      , entry 6 True (t.label CampSleep)
      , entry 7 (any (\c => c.cls == Bishop && alive c) g.party) (t.label CampAppraise), entry 8 True (t.label CampBreak) ] )
  menuLines g BookMenu = bookLines g 0 (take bookPageSize allMonsters) (t.label BookNext)
  menuLines g BookMore = bookLines g bookPageSize (drop bookPageSize allMonsters) (t.label BookPrev)
  menuLines g (BookPage i) =
    case getAt i allMonsters of
      Nothing => ("", [])
      Just k =>
        let (met, slain) = seenOf k g.bestiary
            st = stats k
            -- a guardian falls once, and that tells all
            lv = if guardian k && slain > 0 then 3 else loreLevel slain
        in ( t.monsterName k
           , [text (t.label (BookMet met slain)), text ""]
             ++ (if lv >= 1 then [text (t.label (BookStats (diceText st.hitDice) st.ac st.xp st.gold))] else [])
             ++ (if lv >= 2 then [text (t.label (BookAttack st.toHit (diceText st.damage) st.speed st.minCount st.maxCount))] else [])
             ++ (if lv >= 3 then text "" :: map (truncated plain) (lines (t.label (MonsterLore k)))
                 else [text "", styled dim (t.label (BookHint (loreNext slain `minus` slain)))]) )
  menuLines g QuestLog =
    ( t.label QuestLogTitle
    , (case g.quests of
         [] => [styled dim (t.label NoQuests)]
         qs => concatMap (\(q, _) =>
                 [ text (t.label (QuestName q) ++ "  " ++ show (questProgress g q) ++ "/" ++ show (questGoal q))
                 , styled dim ("  " ++ t.label (QuestGoalText q)) ]) qs)
      ++ (case length g.questsDone of
            0 => []
            n => [styled dim (t.label (DoneCount n))]) )
  menuLines g QuestBoard =
    ( t.label (QuestBoardTitle (length g.quests))
    , map (\(n, q) =>
        let taken = isJust (lookup q g.quests)
            done = not taken && not (offered g q)
            wait = daysUntilOffered g q
            (gold, xp) = questPay q
            tail = if taken then t.label TakenMark else if done && wait > 0 then t.label (WaitMark wait)
                   else if done then t.label DoneMark else "  " ++ t.label (QuestPayText gold xp)
        in entry n (not taken && not done && length g.quests < questLimit)
             (t.label (QuestName q) ++ "  " ++ t.label (QuestShort q) ++ tail))
        (numbered (boardOf g)) )
  menuLines g (GearPick i w) =
    case memberAt i g.party of
      Nothing => ("", [])
      Just c => ( t.label (GearPickTitle c.name w)
                , entry 0 (isJust (gearIn w c)) (t.label (TakeOff (maybe "-" t.gearName (gearIn w c))))
                  :: (case gearChoices g w of
                        [] => [styled dim (t.label NoGearToUse)]
                        ks => map (\(n, i) => entry (S n) (alive c && maybe False (canUse c.cls) (gearOf i)) (t.itemName i)) (numbered ks)) )
  menuLines g TavernMenu =
    ( t.label (TavernTitle (length g.party) (length g.roster))
    , [ entry 0 True (t.label RecruitEntry), entry 1 True (t.label JoinEntry), entry 2 True (t.label LeaveEntry)
      , entry 3 True (t.label OrderEntry), entry 4 True (t.label QuestBoardEntry), entry 5 True (t.label ReportEntry)
      , entry 6 True (t.label ChangeEntry), entry 7 (any canRetire g.party) (t.label RetireEntry) ] )
  menuLines g RaceMenu =
    ( t.label RaceTitle
    , map (\(n, r) => entry n True (padTo 10 (t.label (RaceName r)) ++ t.label (AbilitiesLine (raceBase r)))) (numbered allRaces) )
  menuLines g (StatsMenu r a) =
    let left = pointsLeft g r a in
    ( t.label (StatsTitle r left)
    , map (\(n, v) => entry n (left > 0 && v < abilityMax) (padTo 8 (t.label (AbilityName n)) ++ padTo 4 (show v) ++ worth v))
          (numbered (abilityList a))
      ++ [ entry 6 True (t.label ResetPoints), entry 7 True (t.label Reroll), entry 8 (left == 0) (t.label Decide) ] )
    where
      worth : Int -> String
      worth v = let m = modifier v in if m > 0 then "+" ++ show m else if m < 0 then show m else ""
  menuLines g (ClassMenu r a) =
    ( t.label ClassTitle
    , text (t.label (RaceName r) ++ "  " ++ t.label (AbilitiesLine a))
      :: map (\(n, c) => entry n (qualifies c a)
                            (padTo 8 (t.label (ClassFull c)) ++ padTo 6 ("HP" ++ show (max 1 (startHp c + modifier a.vit)))
                             ++ t.label (ClassNeed c))) (numbered allClasses) )
  menuLines g (SexMenu r _ c) =
    ( t.label SexTitle
    , [ text (t.label (RaceName r) ++ " " ++ t.label (ClassFull c))
      , entry 0 True (t.label (SexName Male)), entry 1 True (t.label (SexName Female)) ] )
  menuLines g (NameEntry r _ c x s) =
    (t.label NameTitle, [text (t.label (RaceName r) ++ " " ++ t.label (SexName x) ++ " " ++ t.label (ClassFull c)), text ("> " ++ s ++ "_")])
  menuLines g ChangeWho = (t.label ChangeWhoTitle, memberEntries alive (\c => t.className c.cls ++ " L" ++ show c.level) g)
  menuLines g (ChangeTo i) =
    case memberAt i g.party of
      Nothing => ("", [])
      Just c =>
        ( t.label (ChangeToTitle c.name)
        , text (t.label (AbilitiesLine c.abilities))
          :: map (\(n, k) => entry n (k /= c.cls && qualifies k c.abilities)
                                 (padTo 8 (t.label (ClassFull k)) ++ t.label (ClassNeed k))) (numbered allClasses) )
  menuLines g JoinMenu =
    ( t.label JoinTitle
    , case g.roster of
        [] => [styled dim (t.label NobodyWaiting)]
        cs => map (\(n, c) => entry n (length g.party < partyLimit)
                                 (padTo (nameLimit + 1) c.name ++ t.label (SexMark c.sex) ++ " " ++ t.className c.cls ++ " L" ++ show c.level ++ " " ++ hpText c))
                  (numbered cs) )
  menuLines g LeaveMenu =
    ( t.label LeaveTitle
    , map (\(i, c) => entry i (canLeave i g.party) (padTo (nameLimit + 1) c.name ++ t.label (SexMark c.sex) ++ " " ++ t.className c.cls ++ " " ++ hpText c))
          (numbered g.party) )
  menuLines g (OrderMenu _ sel) =
    ( t.label (OrderTitle (sel >>= \i => map (.name) (memberAt i g.party)))
    , map (\(i, c) =>
        let s = t.label (RowMark (elem i (frontRow g.party))) ++ " " ++ padTo (nameLimit + 1) c.name ++ t.className c.cls ++ " " ++ hpText c
        in if sel == Just i then truncated (withAttr Bold (fgColor (adapt cm (RGB 255 220 90)) plain)) (pickKey i ++ " " ++ s)
           else entry i True s)
        (numbered g.party) )
  menuLines g FountainMenu = (t.label FountainTitle, memberEntries (const True) (\c => t.label (SexName c.sex)) g)
  menuLines g CasinoMenu =
    ( t.label (CasinoTitle g.gold)
    , [entry 0 True (t.label SlotEntry), entry 1 True (t.label PokerEntry), entry 2 True (t.label RouletteEntry)] )
  menuLines g SlotMenu =
    (t.label (SlotTitle g.gold), stakeEntries g ++ [text "", text (t.label (SlotTable 0)), text (t.label (SlotTable 1))])
  menuLines g PokerBet =
    (t.label (PokerTitle g.gold), stakeEntries g ++ [text "", text (t.label PokerTable1), text (t.label PokerTable2)])
  menuLines g (PokerHold hs) =
    ( t.label (HoldTitle g.stake)
    , case g.hand of
        [] => [styled dim (t.label NoHand)]
        cs => map (\(n, (c, h)) => entry n True (padTo 5 (cardText c) ++ (if h then t.label HeldMark else "")))
                  (numbered (zip (take 5 cs) hs))
              ++ [entry 5 True (t.label DrawEntry)] )
  menuLines g RouletteBet = (t.label (RouletteTitle g.gold), stakeEntries g)
  menuLines g (RouletteKind s) =
    (t.label (BetTitle s), map (\k => entry k True (t.label (BetName k))) [0, 1, 2, 3, 4])
  menuLines g DenMenu =
    ( t.label (DenTitle g.gold)
    , [entry 0 True (t.label DrinkEntry), entry 1 True (t.label ArenaEntry), entry 2 True (t.label TriggerEntry)] )
  menuLines g DrinkWho =
    (t.label DrinkWhoTitle, memberEntries canAct (\c => t.label (VitShort c.abilities.vit)) g)
  menuLines g (DrinkMenu i) =
    case (memberAt i g.party, g.bout) of
      (Just c, Just (_, k)) =>
        ( t.label (DrinkTitle c.name k (drinkPrize k))
        , [ entry 0 True (t.label (MoreCup (drinkChance (S k) c) (drinkPrize (S k))))
          , entry 1 True (t.label (StopCup (drinkPrize k))) ] )
      (Just c, Nothing) =>
        ( t.label (DrinkTitle c.name 0 0)
        , [entry 0 (canAct c && g.gold >= 50) (t.label (FirstCup (drinkChance 1 c)))] )
      _ => (t.label DrinkWhoTitle, [])
  menuLines g ArenaMenu =
    if g.arena == 0
      then (t.label (ArenaTitle g.gold), [entry 0 (all canAct g.party && g.gold >= 200) (t.label ArenaEnterEntry), text "", text (t.label ArenaTable)])
      else (t.label (ArenaBetween g.arena g.purse),
            [entry 0 (g.arena < 5) (t.label (ArenaNextEntry (S g.arena))), entry 1 True (t.label (ArenaQuitEntry g.purse))])
  menuLines g TriggerWho = (t.label TriggerWhoTitle, memberEntries present (\c => "HP" ++ show c.hp) g)
  menuLines g (TriggerStake i) = (t.label TriggerStakeTitle, stakeEntries g)
  menuLines g (RouletteNumber s n) = (t.label NumberTitle, [text ("> " ++ n ++ "_")])
  menuLines g (RiddleMenu r) =
    ( t.label RiddleTitle
    , [text (t.label (RiddleAsk r 0)), text (t.label (RiddleAsk r 1)), text ""]
      ++ map (\k => entry k True (t.label (RiddleChoice r k))) [0, 1, 2, 3] )
  menuLines g YouthMenu = (t.label YouthTitle, memberEntries (\c => present c && c.level > 1) (\c => "L" ++ show c.level ++ " " ++ t.label (AgeYears (years c))) g)
  menuLines g RetireWho = (t.label RetireWhoTitle, memberEntries canRetire (\c => t.label (AgeYears (years c))) g)
  menuLines g (HeirClass i) =
    case memberAt i g.party of
      Nothing => ("", [])
      Just c =>
        let a = heirAbilities c in
        ( t.label (HeirTitle c.name)
        , text (t.label (RaceName c.race) ++ "  " ++ t.label (AbilitiesLine a))
          :: map (\(n, k) => entry n (qualifies k a) (padTo 8 (t.label (ClassFull k)) ++ t.label (ClassNeed k))) (numbered allClasses) )
  menuLines g (HeirSex i k) =
    ( t.label SexTitle
    , [ text (t.label (ClassFull k)), entry 0 True (t.label (SexName Male)), entry 1 True (t.label (SexName Female)) ] )
  menuLines g (HeirName i k x s) =
    (t.label NameTitle, [text (t.label (SexName x) ++ " " ++ t.label (ClassFull k)), text ("> " ++ s ++ "_")])
  menuLines g (History n) =
    ( t.label HistoryTitle
    , case g.notes of
        [] => [styled dim (t.label NoHistory)]
        ns => map noteLine (reverse (take historyRows (drop n ns))) )
  menuLines g HelpMenu = (t.label HelpTitle, map (truncated plain) (lines (t.label HelpText)))
  menuLines g DetailPick = (t.label DetailPickTitle, memberEntries (const True) hpText g)
  menuLines g (Detail i) =
    case memberAt i g.party of
      Nothing => ("", [])
      Just c =>
        let dice = diceText (damageDice c)
            sp = if casts c then "  SP " ++ show c.sp ++ "/" ++ show (maxSp c) else ""
            spells = map t.spellName (spellsOf c)
        in ( c.name
           , [ text (t.label (DetailHead c.cls c.level))
             , text (t.label (RaceName c.race) ++ " " ++ t.label (SexName c.sex) ++ " " ++ t.label (AgeYears (years c))
                     ++ "  " ++ t.label (AbilitiesLine c.abilities))
             , text (hpText c ++ sp)
             , text (t.label (DetailFight (armourClass c) (attackBonus c) dice))
             , text (t.label (DetailXp c.xp (nextLevelAt c.level)))
             , text (t.label (DetailStatus (statusMarks c))) ]
             ++ map (\(n, s) => let line = t.label (SlotLine s (maybe "-" t.gearName (gearIn s c)))
                                in if camping g then entry n True line else text ("  " ++ line))
                    (numbered allSlots)
             ++ [ text ""
             , styled (withAttr Bold plain) (t.label DetailSpells) ]
             ++ (case spells of
                   [] => [styled dim (t.label NoSpellsKnown)]
                   ss => map text (wrapWords 46 ss)) )
  menuLines g (ItemTarget Antidote) =
    (t.giveTitle Antidote, memberEntries (\c => alive c && c.poisoned) hpText g)
  menuLines g (ItemTarget Restorative) =
    (t.giveTitle Restorative, memberEntries (\c => alive c && c.paralyzed) hpText g)
  menuLines g (ItemTarget ManaPotion) =
    (t.giveTitle ManaPotion, memberEntries (\c => alive c && casts c && c.sp < maxSp c) (\c => hpText c ++ " SP" ++ show c.sp) g)
  menuLines g (ItemTarget i) = (t.giveTitle i, memberEntries alive hpText g)
  menuLines g (BattleItems i) =
    ( t.label (BattleItemsTitle (maybe "?" (.name) (memberAt i g.party)))
    , case battleStock g of
        [] => [styled dim t.noItems]
        its => map (\(n, it) => entry n True (t.itemName it ++ " ×" ++ show (count (== it) g.inventory))) (numbered its) )
  menuLines g (ItemAlly _ it) = (t.giveTitle it, memberEntries alive hpText g)
  menuLines g (ItemFoe _ _) = (t.groupTitle, groupEntries g)
  menuLines g CasterMenu =
    ( t.casterTitle
    , map (\(i, c) => entry i (canAct c && c.sp > 0 && not (null (spellsFor g i)))
                             (padTo (nameLimit + 1) c.name ++ t.className c.cls ++ " " ++ hpText c ++ " SP" ++ show c.sp))
          (numbered g.party) )
  menuLines g (SpellMenu i) =
    ( t.spellsTitle (maybe "?" (.name) (memberAt i g.party))
    , case spellsFor g i of
        [] => [styled dim t.noSpells]
        ss => map (\(n, s) => entry n (maybe False (\c => c.sp >= spellCost s) (memberAt i g.party))
                                     (padTo 14 (t.spellName s) ++ "SP" ++ show (spellCost s)))
                  (numbered ss) )
  menuLines g (SpellTarget _ s) = (t.targetTitle s, memberEntries (fitTarget s) hpText g)
  menuLines g (FoeTarget _ _) = (t.groupTitle, groupEntries g)
  menuLines g OptionsMenu =
    ( t.optionsTitle
    , [ entry 0 True (t.languageLabel ++ ": " ++ t.langName)
      , entry 1 True (t.colorLabel ++ ": " ++ t.colorName cm) ] )

  ||| The lines a menu box has for entries, below the title and above
  ||| the guide.
  ||| The rows of a list in the menu box, which is `rows` high.
  menuRows : Int -> Nat
  menuRows rows = cast (rows - 4)

  twoColumns : Menu -> Bool
  twoColumns ItemMenu = True
  twoColumns SellMenu = True
  twoColumns (SpellMenu _) = True
  twoColumns _ = False

  menuBox : Model -> Game -> Menu -> Node Msg
  menuBox m g menu =
    let (title, entries) = menuLines g menu
        guide = case menu of
                  NameEntry _ _ _ _ _ => t.label NameGuide
                  HeirName _ _ _ _ => t.label NameGuide
                  RouletteNumber _ _ => t.label NumberGuide
                  Detail _ => if camping g then t.menuGuide else t.label DetailGuide
                  History _ => t.label HistoryGuide
                  _ => t.menuGuide
        -- Long lists of things carried, and of spells, go into two columns to fit the box.
        rs = menuRows (lenInt m.view.canvasHeight)
        body = if length entries > rs && twoColumns menu
                 then [row [] [column [width (Cells (cast (m.view.canvasWidth `div` 2)))] (take rs entries), column [] (drop rs entries)]]
                 else entries
    in column [] ([styled (withAttr Bold plain) title, text ""] ++ body ++ [text "", styled dim guide])

  ||| What shows in a terminal too small for the screen: how small it is
  ||| and how large it must be.
  tooSmallNote : Model -> Node Msg
  tooSmallNote m =
    column []
      [ styled (withAttr Bold plain) (t.label WidenTerminal)
      , text (t.terminalSize m.cols m.rows minCols minRows) ]

  export
  view : Model -> Node Msg
  view m =
    if tooSmall m then tooSmallNote m else
    let vr = cast {to = Nat} (lenInt m.view.canvasHeight) in
    column []
      [ row []
          [ box [width (Cells m.view.canvasWidth), height (Cells m.view.canvasHeight)]
                [if m.menu == NoMenu then canvas m.view else menuBox m m.game m.menu]
          , column [width (Cells 1)] (replicate vr (styled rule "│"))
          , column [width (Cells (cast panelW))]
              ([topPanel m] ++ map line (status m.game)
               ++ map (memberLine (nameCols m.game.party) (chooserOf m.game) (woundedName (flashNow m))) (numbered m.game.party)
               -- A smaller party keeps the rows below in place.
               ++ replicate (partyLimit `minus` length m.game.party) (text ""))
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
    'x' => Just Interact
    _ => Nothing
exploreKey _ = Nothing

||| The screens that only show things, open in battle and after the end too.
lookMenu : Input -> Maybe Menu
lookMenu (Press (KChar 'v') _) = Just DetailPick
lookMenu (Press (KChar 'm') _) = Just (History 0)
lookMenu (Press (KChar '?') _) = Just HelpMenu
lookMenu _ = Nothing

exploreMenu : Input -> Maybe Menu
exploreMenu (Press (KChar 'c') _) = Just CampMenu
exploreMenu (Press (KChar 'v') _) = Nothing
exploreMenu (Press (KChar 'o') _) = Just OptionsMenu
exploreMenu i = lookMenu i

||| Keys while a menu is open: digits choose, Esc closes, Backspace goes back.
menuKey : Input -> Maybe Msg
menuKey (Press KEscape _) = Just Close
menuKey (Press KBackspace _) = Just Back
menuKey (Press (KChar c) _) =
  if c >= '1' && c <= '9' then Just (Pick (cast (ord c - ord '1')))
  else if c >= 'a' && c <= 'z' then Just (Pick (cast (ord c - ord 'a' + 9)))
  else if c >= 'A' && c <= 'Z' then Just (Pick (cast (ord c - ord 'A' + 35))) else Nothing
menuKey _ = Nothing

isHistory : Menu -> Bool
isHistory (History _) = True
isHistory _ = False

||| Keys in the message history: up for older, down for newer.
historyKey : Input -> Maybe Msg
historyKey (Press KUp _) = Just (Scroll 1)
historyKey (Press KDown _) = Just (Scroll (-1))
historyKey (Press KPageUp _) = Just (Scroll (cast historyRows))
historyKey (Press KPageDown _) = Just (Scroll (- cast historyRows))
historyKey (Press (KChar 'k') _) = Just (Scroll 1)
historyKey (Press (KChar 'j') _) = Just (Scroll (-1))
historyKey (Press (KChar 'w') _) = Just (Scroll 1)
historyKey (Press (KChar 's') _) = Just (Scroll (-1))
historyKey (Press KEscape _) = Just Close
historyKey (Press KBackspace _) = Just Close
historyKey (Press (KChar 'm') _) = Just Close
historyKey _ = Nothing

||| Keys while typing a name: letters are typed, Enter accepts.
nameKey : Input -> Maybe Msg
nameKey (Press KEscape _) = Just Close
nameKey (Press KBackspace _) = Just Erase
nameKey (Press KEnter _) = Just (Pick 0)
nameKey (Press (KChar c) mods) = if mods.ctrl || mods.alt then Nothing else Just (TypeChar c)
nameKey _ = Nothing

battleKey : Input -> Maybe Command
battleKey (Press KBackspace _) = Just Undo
battleKey (Press (KChar 'p') _) = Just (Give Parry)

battleKey (Press (KChar 'r') _) = Just Run
battleKey _ = Nothing

defeatKey : Input -> Maybe Command
defeatKey (Press (KChar 'n') _) = Just Restart
defeatKey _ = Nothing

raidKey : Input -> Maybe Command
raidKey (Press (KChar 'r') _) = Just Resist
raidKey (Press (KChar 's') _) = Just Surrender
raidKey _ = Nothing

||| Enter away from a door: at a spring of the Spring Cave its menu opens.
springOr : Game -> Msg
springOr g =
  case facingRiddle g of
    Just r => Open (RiddleMenu r)
    Nothing => springOr' g
  where
    springOr' : Game -> Msg
    springOr' g =
      if atFountain g then Open FountainMenu
      else if atYouthSpring g then Open YouthMenu
      else Act Interact

||| Enter at a facility's door.
facilityMsg : Facility -> Maybe Msg
facilityMsg Shop = Just (Open ShopMenu)
facilityMsg Inn = Just (Open InnMenu)
facilityMsg Chapel = Just (Open TempleMenu)
facilityMsg Tavern = Just (Open TavernMenu)
facilityMsg Casino = Just (Open CasinoMenu)
facilityMsg Den = Just (Open DenMenu)

||| Enter at a door: its menu, or, shut at this hour, a knock.
doorMsg : Game -> Facility -> Maybe Msg
doorMsg g f = if isOpen f g.clock then facilityMsg f else Just (Act Knock)

keyMsg : Model -> Input -> Maybe Msg
keyMsg m i =
  if isCtrlC i then Just Exit else
  if m.hidden > 0 then (case i of { Press _ _ => Just Skip; _ => Nothing }) else
  if typing m.menu then nameKey i else
  if isHistory m.menu then historyKey i else
  if m.menu /= NoMenu then menuKey i else
  case i of
    Press KEscape _ => Just Exit
    _ => case m.game.mode of
           Exploring =>
             case (i, facilityHere m.game) of
               (Press KEnter _, Just f) => doorMsg m.game f
               (Press (KChar 'x') _, Just f) => doorMsg m.game f
               (Press KEnter _, Nothing) => Just (springOr m.game)
               (Press (KChar 'x') _, Nothing) => Just (springOr m.game)
               _ => maybe (map Act (exploreKey i)) (Just . Open) (exploreMenu i)
           Fighting b =>
             case (i, chooser m.game.party b) of
               (Press (KChar 'c') _, Just who) => Just (Open (SpellMenu who))
               (Press (KChar 'i') _, Just who) => Just (Open (BattleItems who))
               (Press (KChar 'f') _, Just who) =>
                 if not (canOrder m.game.party who (Fight 0)) then Nothing
                 else Just (either Open Act (fightChoice m.game who))
               _ => maybe (map Act (battleKey i)) (Just . Open) (lookMenu i)
           Raided => maybe (map Act (raidKey i)) (Just . Open) (lookMenu i)
           _ => maybe (map Act (defeatKey i)) (Just . Open) (lookMenu i)

||| The text of a row: one line of text, or a row of them side by side, as
||| the battle guide is.
textOf : Node Msg -> Maybe String
textOf (Text _ _ s) = Just s
textOf (Box _ cs) = concat <$> traverse textOf cs
textOf _ = Nothing

||| The key a guide or an entry names in its word `w`: a single character,
||| or Enter, BS or Esc.
keyNamed : String -> Maybe Key
keyNamed "Enter" = Just KEnter
keyNamed "BS" = Just KBackspace
keyNamed "Esc" = Just KEscape
keyNamed w = case unpack w of
  [c] => if ord c > 32 && ord c < 127 then Just (KChar c) else Nothing
  _ => Nothing

||| The key named where a row of text is clicked, at column `x`: the key that
||| starts the word clicked ("cキャンプ"), the word itself ("f", "Enter"), or
||| the key just before it ("f 戦う" clicked on "戦う").  A word like "w/s"
||| names two keys and none is taken.
export
keyAt : Int -> String -> Maybe Key
keyAt x s = go Nothing 0 (words' (unpack s))
  where
    -- The words of the row with their widths in cells; the spaces count as
    -- words too, so the columns add up.
    words' : List Char -> List (List Char)
    words' [] = []
    words' cs@(c :: _) =
      let sp = c == ' '
          (w, rest) = span (\d => (d == ' ') == sp) cs
      in w :: words' rest

    cells : List Char -> Int
    cells cs = cast (sum (map (cast {to = Integer} . charWidth) cs))

    ascii : Char -> Bool
    ascii c = ord c < 128

    keyOf : Maybe (List Char) -> List Char -> Maybe Key
    keyOf prev w =
      let lead = takeWhile ascii w
      in if not (null lead) && length lead < length w then keyNamed (pack lead)
         else keyNamed (pack w) <|> (prev >>= keyNamed . pack)

    go : Maybe (List Char) -> Int -> List (List Char) -> Maybe Key
    go _ _ [] = Nothing
    go prev at (w :: ws) =
      let next = at + cells w
      in if x < next then (if all (== ' ') w then (if length w == 1 then prev >>= keyNamed . pack else Nothing) else keyOf prev w)
         else go (if all (== ' ') w then prev else Just w) next ws

||| What a click or a turn of the wheel does: the same as the key it points
||| at.  Below the view, the key that the guide or the log names where it is
||| clicked; in a menu, the key of the entry clicked; in the view while
||| exploring, a step (the middle) or a turn (the left and right quarters).
mouseMsg : Model -> MouseEvent -> Maybe Msg
mouseMsg m e =
  if tooSmall m || typing m.menu then Nothing else
  case (e.button, e.action) of
    (WheelUp, _) => if isHistory m.menu then Just (Scroll 3) else Nothing
    (WheelDown, _) => if isHistory m.menu then Just (Scroll (-3)) else Nothing
    (LeftButton, ButtonDown) => clicked >>= \k => keyMsg m (Press k noMods)
    _ => Nothing
  where
    x, y, vw, vr : Int
    x = lenInt e.column
    y = lenInt e.row
    vw = lenInt m.view.canvasWidth
    vr = lenInt m.view.canvasHeight

    firstKey : String -> Maybe Key
    firstKey s = case words s of
      (w :: _) => keyNamed w
      [] => Nothing

    guideOf : Menu -> Maybe String
    guideOf menu =
      case menuBox m.text m.colorMode m m.game menu of
        Box _ cs => last' cs >>= textOf
        _ => Nothing

    -- In the menu box: the title, a blank row, the entries (in two columns
    -- when `menuBox` puts them so), a blank row and the guide.  An entry is
    -- chosen wherever its row is clicked; the guide names a key per word.
    inMenu : Maybe Key
    inMenu =
      let (_, entries) = menuLines m.text m.colorMode m.game m.menu
          rs = menuRows m.text m.colorMode vr
          split = length entries > rs && twoColumns m.text m.colorMode m.menu
          body = if split then rs else length entries
          r = cast {to = Nat} (y - 2)
          col = if split && x >= vw `div` 2 then 1 else 0
      in if y < 2 then Nothing
         else if r < body then getAt (r + col * rs) entries >>= textOf >>= firstKey
         else if r == body + 1 then guideOf m.menu >>= keyAt x
         else Nothing

    inView : Maybe Key
    inView =
      case m.game.mode of
        Exploring =>
          if x < vw `div` 4 then Just (KChar 'a')
          else if x >= vw - vw `div` 4 then Just (KChar 'd')
          else if y >= vr - vr `div` 4 then Just (KChar 's')
          else Just (KChar 'w')
        _ => Nothing

    clicked : Maybe Key
    clicked =
      if m.hidden > 0 then Just KEnter
      else if y >= vr then getAt (cast (y - vr)) (bottom m.text m.colorMode m) >>= textOf >>= keyAt x
      else if x >= vw then Nothing
      else if m.menu /= NoMenu then (if isHistory m.menu then Nothing else inMenu)
      else inView

export
subs : Model -> List (Sub Msg)
subs m = [OnInput (keyMsg m), OnMouse (mouseMsg m), OnResize (\c, r => Resized (cast c) (cast r))]

export
program : Model -> Program Model Msg
program m = MkProgram (m, NoCmd) update (\m => view m.text m.colorMode m) subs

||| Monster pictures: 16 x 16 pixels, drawn twice as large in the middle
||| of the view.  Each character names a colour of the palette in
||| `Render.Theme`; '.' is transparent.
module LambdaCrawl.Render.Sprite

import Data.List
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Level
import LambdaCrawl.Render.Size

%default total

slime : List String
slime =
  [ "................"
  , "................"
  , "................"
  , "................"
  , "................"
  , "......gggg......"
  , "....gggggggg...."
  , "...gggggggggg..."
  , "..ggwkggggwkggg."
  , "..gggggggggggg.."
  , ".gggggggggggggg."
  , ".ggggGGGGGGgggg."
  , ".gggggggggggggg."
  , "GGGgggggggggGGGG"
  , ".GGGGGGGGGGGGGG."
  , "................"
  ]

giantRat : List String
giantRat =
  [ "................"
  , "................"
  , "................"
  , "................"
  , "................"
  , "................"
  , "..bb............"
  , ".bbbb..........."
  , "bbkbbbbbbbb....."
  , "rbbbbbbbbbbbb..."
  , ".bbbbbbbbbbbbbb."
  , "..bbbbbbbbbbbbbp"
  , "..bbbbbbbbbbb.pp"
  , "...b.b....b.b..p"
  , "..pp.pp..pp.pp.."
  , "................"
  ]

kobold : List String
kobold =
  [ ".............w.."
  , "............www."
  , ".....rrrr....y.."
  , "....rrrrrr...y.."
  , "....rkrrkr...y.."
  , "....rrrrrr...y.."
  , ".....rwwr....y.."
  , "......rr.....y.."
  , "....bbbbbb..ry.."
  , "...rbbbbbbrrry.."
  , "...r.bbbbbb..y.."
  , "...r.bbbbbb..y.."
  , ".....bb..bb..y.."
  , ".....rr..rr..y.."
  , "....rrr..rrr.y.."
  , "................"
  ]

skeleton : List String
skeleton =
  [ "......WWWW......"
  , ".....WWWWWW..w.."
  , ".....WkWWkW..w.."
  , ".....WWWWWW..w.."
  , "......WkkW...w.."
  , ".......WW....w.."
  , "....WWWWWWWW.y.."
  , "...W..W.W..WWy.."
  , "...W..WWW......."
  , "...W...W........"
  , "......WWW......."
  , ".....W...W......"
  , ".....W...W......"
  , ".....W...W......"
  , "....WW...WW....."
  , "................"
  ]

bat : List String
bat =
  [ "................"
  , "................"
  , "................"
  , "................"
  , "................"
  , "V..............V"
  , "VV....v..v....VV"
  , "VVV...vvvv...VVV"
  , "VVVV.vvvvvv.VVVV"
  , "VVVVVvrvvrvVVVVV"
  , ".VVVVvvvvvvVVVV."
  , "..VV.vvwwvv.VV.."
  , "...V..vvvv..V..."
  , "......v..v......"
  , "................"
  , "................"
  ]

zombie : List String
zombie =
  [ "................"
  , "......zzzz......"
  , ".....zzzzzz....."
  , ".....zkzzkz....."
  , ".....zzzzzz....."
  , "......zkkz......"
  , ".......zz......."
  , "..zzzccccccc...."
  , ".zz.zccccccc...."
  , "zz...ccccccczzz."
  , ".....ccc.ccc...."
  , ".....cc...cc...."
  , ".....zz...cc...."
  , ".....zz...zz...."
  , "....zzz...zzz..."
  , "................"
  ]

ogre : List String
ogre =
  [ "....oooooo......"
  , "...oooooooo....."
  , "...okooooko....y"
  , "...oooooooo...yy"
  , "....owwwwo....yy"
  , ".....oooo.....yy"
  , "..oooooooooooyy."
  , ".oooooooooooooo."
  , "oo.oooooooooo..."
  , "oo.oooooooooo..."
  , "...bbbbbbbbbb..."
  , "...bbbbbbbbbb..."
  , "....ooo..ooo...."
  , "....ooo..ooo...."
  , "...oooo..oooo..."
  , "................"
  ]

wraith : List String
wraith =
  [ "................"
  , "......BBBB......"
  , ".....BBBBBB....."
  , "....BBkBBkBB...."
  , "....BBBBBBBB...."
  , "....BBBkkBBB...."
  , "...BBBBBBBBBB..."
  , "..BBwBBBBBBwBB.."
  , ".BBw.BBBBBB.wBB."
  , ".Bw..BBBBBB..wB."
  , "....BBBBBBBB...."
  , "....BBBBBBBB...."
  , "...BBB.BB.BBB..."
  , "...BB..BB..BB..."
  , "..B....B....B..."
  , "................"
  ]

||| A brass automaton with red eyes and a gear in its chest.
automaton : List String
automaton =
  [ "................"
  , ".....ssssss....."
  , ".....sRssRs....."
  , ".....ssssss....."
  , "......skks......"
  , "...yyyyyyyyyy..."
  , "..yy.yOOOOy.yy.."
  , "..s..yOkkOy..s.."
  , "..s..yOOOOy..s.."
  , "..k..yyyyyy..k.."
  , ".....ss..ss....."
  , ".....ss..ss....."
  , ".....ss..ss....."
  , "....yyy..yyy...."
  , "................"
  , "................"
  ]

||| A ghoul of the night roads: grey-green skin, rags and long claws.
ghoul : List String
ghoul =
  [ "................"
  , "......zzzz......"
  , ".....zRzzRz....."
  , ".....zzzzzz....."
  , "......zkkz......"
  , "....cccccccc...."
  , "...zcc.cc.ccz..."
  , "..zz.cccccc.zz.."
  , "..w..cccccc..w.."
  , ".....cc..cc....."
  , ".....zz..zz....."
  , ".....zz..zz....."
  , "....zz....zz...."
  , "...ww......ww..."
  , "................"
  , "................"
  ]

||| A werewolf under the moon: brown fur, yellow eyes, white fangs.
werewolf : List String
werewolf =
  [ "....b......b...."
  , "....bb....bb...."
  , ".....bbbbbb....."
  , "....bObbbbOb...."
  , "....bbbbbbbb...."
  , ".....bwkkwb....."
  , "...bbbbbbbbbb..."
  , "..bb.bbooobb.bb."
  , ".bb..boooob...bb"
  , ".w...bbbbbb....w"
  , ".....bb..bb....."
  , "....bb....bb...."
  , "....bb....bb...."
  , "...www....www..."
  , "................"
  , "................"
  ]

||| One of Raul's watch: a steel helmet, a red tabard and a spear.
watchman : List String
watchman =
  [ "..........b....."
  , ".....ssss.b....."
  , "....ssssss.b...."
  , "....spppps.b...."
  , ".....pkkp..b...."
  , ".....pppp..b...."
  , "...RRRRRRRRpb..."
  , "..pRRRyyRRR.b..."
  , "..p.RRyyRR..b..."
  , "..p.RRRRRR..b..."
  , ".....bbbb...b..."
  , ".....ss.ss..b..."
  , ".....ss.ss......"
  , ".....ss.ss......"
  , "....kkk.kkk....."
  , "................"
  ]

||| A spider of brass and steel, its body one great cog.
cogSpider : List String
cogSpider =
  [ "................"
  , "................"
  , "................"
  , "..s..........s.."
  , "...s..yyyy..s..."
  , "....syOyyOys...."
  , ".sssyyykkyyysss."
  , "s...yOyRRyOy...s"
  , ".sssyyykkyyysss."
  , "....syOyyOys...."
  , "...s..yyyy..s..."
  , "..s..........s.."
  , ".s............s."
  , "................"
  , "................"
  , "................"
  ]

||| A wraith in a violet hood, holding an hourglass.
timeWraith : List String
timeWraith =
  [ "................"
  , "......VVVV......"
  , ".....VVVVVV....."
  , "....VVkVVkVV...."
  , "....VVVVVVVV...."
  , "....VVVkkVVV...."
  , "...VVVVVVVVVV..."
  , "..VVvVVOOOVvVV.."
  , ".VVv.VVyOyV.vVV."
  , ".Vv..VVVOVV..vV."
  , "....VVVyOyVV...."
  , "....VVOOOOVV...."
  , "...VVV.VV.VVV..."
  , "...VV..VV..VV..."
  , "..V....V....V..."
  , "................"
  ]

troll : List String
troll =
  [ "................"
  , ".....zzzzzz....."
  , "....zzkzzkzz...."
  , "....zzzzzzzz...."
  , "....zzwzzwzz...."
  , "...GzzzzzzzzG..."
  , "..GGzzzzzzzzGG.."
  , ".zzGGzzzzzzGGzz."
  , ".zz.GGzzzzGG.zz."
  , ".zz..zzzzzz..zz."
  , ".kk..zzzzzz..kk."
  , ".....GGGGGG....."
  , ".....zz..zz....."
  , ".....zz..zz....."
  , "....zzz..zzz...."
  , "................"
  ]

salamander : List String
salamander =
  [ "................"
  , "................"
  , "..........O....."
  , ".........OyO...."
  , "........OyyyO..."
  , "..rrr...OOyOO..."
  , ".rkrrr...OOO...."
  , "rrrrrrr.....r..."
  , ".rrrrrrrrrrrr..."
  , "..rrrrrrrrrrr..."
  , "...rrrrrrrrr...."
  , "...r.r...r.r...."
  , "..rr.rr.rr.rr..."
  , "................"
  , "................"
  , "................"
  ]

darkMage : List String
darkMage =
  [ "................"
  , "......VVVV......"
  , ".....VVVVVV....."
  , "....VVkkkkVV..O."
  , "....VkOkkOkV.OyO"
  , "....VVkkkkVV..O."
  , ".....VVVVVV...y."
  , "....vVVVVVVv..y."
  , "...vvVVVVVVvv.y."
  , "..vv.VVVVVV.vvy."
  , "..v..VVVVVV...y."
  , ".....VVVVVV...y."
  , "....VVVVVVVV..y."
  , "....VVVVVVVV..y."
  , "...VVVVVVVVVV.y."
  , "................"
  ]

dragon : List String
dragon =
  [ "................"
  , "..R..........R.."
  , "..RR...RR...RR.."
  , "...RRRRRRRRRR..."
  , "..RRkRRRRRRkRR.."
  , "..RRRRRRRRRRRR.."
  , "RR.RRwRRRRwRR.RR"
  , "RRR.RRRRRRRR.RRR"
  , "RRRRRRRRRRRRRRRR"
  , ".RRRRrrrrrrRRRR."
  , "..RRrrrrrrrrRR.."
  , "...RrrOOOOrrR..."
  , "...RRrrrrrrRR..."
  , "..RR.RR..RR.RR.."
  , ".RR..RR..RR..RR."
  , "................"
  ]

lizardman : List String
lizardman =
  [ "................"
  , ".....GGGG......."
  , "....GGyGGG......"
  , "....GGGGGGG....."
  , ".....GGGg......b"
  , "......GG......b."
  , "....GGGGGG...b.."
  , "...GG.GGGG.GGb.."
  , "...G..GGGG..b..."
  , "......GgGG.b...."
  , "......GGGG......"
  , ".....GG..GG....."
  , ".....G....G....."
  , "....GG....GG...."
  , "..........GGGG.."
  , "................"
  ]

yeti : List String
yeti =
  [ "................"
  , ".....wwwwww....."
  , "....wwwwwwww...."
  , "....wkwwwwkw...."
  , "....wwwrrwww...."
  , "...wwwwwwwwww..."
  , "..wwwWwwwwWwww.."
  , ".www.WwwwwW.www."
  , ".ww..wwwwww..ww."
  , ".kk..wwwwww..kk."
  , ".....WwwwwW....."
  , ".....ww..ww....."
  , ".....ww..ww....."
  , "....www..www...."
  , "................"
  , "................"
  ]

mummy : List String
mummy =
  [ "................"
  , "......WWWW......"
  , ".....WyWWyW....."
  , ".....WRWWRW....."
  , ".....WWyyWW....."
  , "......WWWW......"
  , "....WWyWWyWW...."
  , "...WW.WWWW.WW..."
  , "...Wy.WyWW.yW..."
  , "......WWyW......"
  , "......WWWW......"
  , "......Wy.WW....."
  , "......WW.yW....."
  , ".....WWW.WWW...."
  , "................"
  , "................"
  ]

golem : List String
golem =
  [ "................"
  , ".....ssssss....."
  , "....ssssssss...."
  , "....sOssssOs...."
  , "....ssssssss...."
  , "..ssssssssssss.."
  , ".sssscsssscssss."
  , ".ss.ssssssss.ss."
  , ".ss.sscsscss.ss."
  , ".cc.ssssssss.cc."
  , "....ssssssss...."
  , "....sss..sss...."
  , "....sss..sss...."
  , "...cccc..cccc..."
  , "................"
  , "................"
  ]

deathKnight : List String
deathKnight =
  [ "................"
  , "......VVVV......"
  , ".....VvvvvV....."
  , ".....VRvvRV....."
  , "......VVVV.....B"
  , "....VVvvvvVV..B."
  , "...VVvvvvvvVVB.."
  , "...Vv.vvvv.vVB.."
  , "...Vv.vvvv.VV..."
  , "..VVV.vvvv......"
  , "......VVVV......"
  , ".....Vv..vV....."
  , ".....Vv..vV....."
  , "....VVV..VVV...."
  , "................"
  , "................"
  ]

fireGiant : List String
fireGiant =
  [ "....O..O..O....."
  , "...ROROORORO...."
  , "....rrrrrrr....."
  , "....rkrrrkr....."
  , "....rrrrrrr....."
  , "..rrrrrrrrrrr..."
  , ".rrrRrrrrrRrrr.."
  , ".rr.rrrrrrr.rr.."
  , ".rr.rrrRrrr.rr.."
  , ".OO.rrrrrrr.OO.."
  , "....rrrrrrr....."
  , "....rrr.rrr....."
  , "....rrr.rrr....."
  , "...rrrr.rrrr...."
  , "................"
  , "................"
  ]

||| A chest on the floor: dark wood bound with brass.
chestRows : List String
chestRows =
  [ "................"
  , "................"
  , "................"
  , "................"
  , "................"
  , "................"
  , "..bbbbbbbbbbbb.."
  , ".bkbbbbbbbbbbkb."
  , ".bbbbbbbbbbbbbb."
  , ".yyyyyyyyyyyyyy."
  , ".bbbbbbyybbbbbb."
  , ".bbbbbbkkbbbbbb."
  , ".bbbbbbbbbbbbbb."
  , ".bbbbbbbbbbbbbb."
  , ".yyyyyyyyyyyyyy."
  , "................"
  ]

||| Stairs going down: steps into a dark hole in the floor.
downRows : List String
downRows =
  [ "................"
  , "................"
  , "................"
  , "................"
  , "................"
  , "................"
  , "................"
  , "................"
  , "..ssssssssssss.."
  , ".sWWWWWWWWWWWWs."
  , ".skkkkkkkkkkkks."
  , ".skWWWWWWWWWWks."
  , ".skkkkkkkkkkkks."
  , ".skkWWWWWWWWkks."
  , ".skkkkkkkkkkkks."
  , "................"
  ]

||| Stairs going up: stone steps rising away.
upRows : List String
upRows =
  [ "................"
  , "................"
  , "................"
  , "................"
  , "......WWWW......"
  , "......ssss......"
  , ".....WWWWWW....."
  , ".....ssssss....."
  , "....WWWWWWWW...."
  , "....ssssssss...."
  , "...WWWWWWWWWW..."
  , "...ssssssssss..."
  , "..WWWWWWWWWWWW.."
  , "..ssssssssssss.."
  , "..ssssssssssss.."
  , "................"
  ]

||| A broad tree beside the road.
export
treePicture : List (List Char)
treePicture = map unpack
  [ "......gggg......"
  , "....gggGgggg...."
  , "...ggGgggggGg..."
  , "..gggggGggggggg."
  , ".ggGggggggGgggg."
  , ".gggggGgggggGgg."
  , ".ggggggggGggggg."
  , "..ggGgggggggGg.."
  , "...gggggGgggg..."
  , ".....ggbbbgg...."
  , "......bbbb......"
  , "......bbbb......"
  , "......bbbb......"
  , ".....bbbbbb....."
  , "................"
  , "................"
  ]

||| The picture of a thing on the floor, if it has one, and how much of
||| the cell's width it takes, in percent.
export
propPicture : Feature -> Maybe (Int, List (List Char))
propPicture Chest = Just (70, map unpack chestRows)
propPicture DownStairs = Just (100, map unpack downRows)
propPicture UpStairs = Just (100, map unpack upRows)
propPicture _ = Nothing

||| A picture with some palette characters swapped.
recolour : List (Char, Char) -> String -> String
recolour swaps = pack . map (\c => maybe c id (lookup c swaps)) . unpack

export
sprite : MonsterKind -> List (List Char)
sprite k = map unpack (rows k)
  where
    rows : MonsterKind -> List String
    rows Slime = slime
    rows GiantRat = giantRat
    rows Kobold = kobold
    rows Skeleton = skeleton
    rows Bat = bat
    rows Zombie = zombie
    rows Ogre = ogre
    rows Wraith = wraith
    rows Troll = troll
    rows Salamander = salamander
    rows DarkMage = darkMage
    rows TimeWraith = timeWraith
    rows Automaton = automaton
    rows CogSpider = cogSpider
    rows Watchman = watchman
    rows Ghoul = ghoul
    rows Werewolf = werewolf
    rows Dragon = dragon
    rows Lizardman = lizardman
    rows Yeti = yeti
    rows Mummy = mummy
    rows Golem = golem
    rows DeathKnight = deathKnight
    rows FireGiant = fireGiant
    -- the two fiends of the Spring: the dark mage's shape, robed in
    -- crimson and in steel
    rows Succubus = map (recolour [('V', 'R'), ('v', 'r')]) darkMage
    rows Incubus = map (recolour [('V', 's'), ('v', 'B')]) darkMage
    -- a guardian looks like the kind it is a greater one of
    rows RatKing = giantRat
    rows DrownedCaptain = zombie
    rows Pharaoh = mummy
    rows LizardKing = lizardman
    rows YetiKing = yeti
    rows IronColossus = golem
    rows SpringKeeper = timeWraith
    rows FrostKnight = deathKnight
    rows Archmage = darkMage
    rows FlameKing = fireGiant


nth : Nat -> List a -> Maybe a
nth _ [] = Nothing
nth Z (x :: _) = Just x
nth (S k) (_ :: xs) = nth k xs

||| The palette character at view pixel (x, y), if the sprite covers it.
||| The sprite fills x 8..39, y 6..37 of the 48 x 40 view.
export
spriteAt : List (List Char) -> Int -> Int -> Maybe Char
spriteAt rows x y =
  if x < 8 || y < 6 then Nothing else
  case nth (cast ((y - 6) `div` 2)) rows >>= nth (cast ((x - 8) `div` 2)) of
    Just '.' => Nothing
    other => other

||| The picture with a dark rim (`K`) on every clear cell beside the shape,
||| so a monster stands out from any wall or sky behind it.
export
outlined : List (List Char) -> List (List Char)
outlined rows = map (\(y, row) => map (\(x, c) => if c == '.' && any solid (around x y) then 'K' else c) (number row)) (number rows)
  where
    number : List a -> List (Int, a)
    number xs = zip [0 .. cast (length xs) - 1] xs

    cell : Int -> Int -> Maybe Char
    cell x y = if x < 0 || y < 0 then Nothing else nth (cast y) rows >>= nth (cast x)

    solid : (Int, Int) -> Bool
    solid (x, y) = maybe False (/= '.') (cell x y)

    around : Int -> Int -> List (Int, Int)
    around x y = [(x - 1, y), (x + 1, y), (x, y - 1), (x, y + 1)]

||| A monster picture placed in the view: its rows, the top-left pixel and
||| the side of the square it fills.
public export
record Placed where
  constructor MkPlaced
  rows : List (List Char)
  left : Int
  top : Int
  side : Int

||| The palette character of a placed picture at view pixel (x, y), taking
||| the nearest of its 16 x 16 cells.
export
placedAt : Placed -> Int -> Int -> Maybe Char
placedAt p x y =
  if x < p.left || y < p.top || x >= p.left + p.side || y >= p.top + p.side || p.side <= 0 then Nothing else
  case nth (cast (((y - p.top) * 16) `div` p.side)) p.rows >>= nth (cast (((x - p.left) * 16) `div` p.side)) of
    Just '.' => Nothing
    other => other

||| The shadow a placed picture casts on the floor: a flat ellipse under
||| its lowest row, as wide as the bottom of its shape and some more.  The
||| centre and the half width are in half pixels.
public export
record Shadow where
  constructor MkShadow
  cx2 : Int
  rx2 : Int
  cy : Int
  ry : Int

||| The shadow of a placed picture, if it shows anything.
export
shadowOf : Placed -> Maybe Shadow
shadowOf p =
  let rowsWith = filter (not . null . solidCols . snd) (zip [0 .. cast (length p.rows) - 1] p.rows)
  in case reverse rowsWith of
       [] => Nothing
       bottom@((lowest, _) :: _) =>
         let cols = concatMap (solidCols . snd) (take 3 bottom)
             lo = foldr min 15 cols
             hi = foldr max 0 cols
         in Just (MkShadow (2 * p.left + ((lo + hi + 1) * p.side) `div` 16)
                           (((hi - lo + 1) * p.side) `div` 16 + p.side `div` 3)
                           (p.top + ((lowest + 1) * p.side) `div` 16 - 1)
                           (max 2 (p.side `div` 8)))
  where
    solidCols : List Char -> List Int
    solidCols row = map fst (filter ((/= '.') . snd) (zip [0 .. cast (length row) - 1] row))

||| Whether view pixel (x, y) lies in one of the shadows.
export
inShadow : List Shadow -> Int -> Int -> Bool
inShadow ss x y = any inside ss
  where
    inside : Shadow -> Bool
    inside s =
      let dx2 = 2 * x + 1 - s.cx2
          dy = y - s.cy
      in dx2 * dx2 * s.ry * s.ry + 4 * dy * dy * s.rx2 * s.rx2 <= s.rx2 * s.rx2 * s.ry * s.ry

||| Whether view pixel (x, y) lies in the shadow of one of the pictures.
export
shadowAt : List Placed -> Int -> Int -> Bool
shadowAt ps = inShadow (mapMaybe shadowOf ps)

||| Where the pictures of the groups standing go, the front group first:
||| one fills the middle; two or three stand side by side on the same
||| ground line, the front one biggest.
export
battleLayout : List (List (List Char)) -> List Placed
battleLayout [a] = [MkPlaced a 8 6 32]
battleLayout [a, b] = [MkPlaced a 1 10 28, MkPlaced b 29 20 18]
battleLayout (a :: b :: c :: _) = [MkPlaced a 1 18 20, MkPlaced b 22 25 13, MkPlaced c 35 25 13]
battleLayout [] = []

||| The same places in a view of size `sz`: the base layout scaled.
export
battleLayoutIn : ViewSize -> List (List (List Char)) -> List Placed
battleLayoutIn sz pics = map scale (battleLayout pics)
  where
    scale : Placed -> Placed
    scale p = { left := scaleX sz p.left, top := scaleY sz p.top, side := scaleY sz p.side } p

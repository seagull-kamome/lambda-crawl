||| Monster pictures: 16 x 16 pixels, drawn twice as large in the middle
||| of the view.  Each character names a colour of the palette in
||| `Render.Theme`; '.' is transparent.
module LambdaCrawl.Render.Sprite

import LambdaCrawl.Core.Monster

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

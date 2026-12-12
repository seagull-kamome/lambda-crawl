||| The words the player reads.
module LambdaCrawl.App.Text

import LambdaCrawl.Core.Game
import LambdaCrawl.Core.Geometry

%default total

export
noteText : Note -> String
noteText Bumped = "壁にぶつかった。"
noteText ThroughDoor = "扉をくぐった。"

export
dirName : Dir -> String
dirName North = "北"
dirName East = "東"
dirName South = "南"
dirName West = "西"

export
keyGuide : String
keyGuide = "w/↑ 前進  s/↓ 後退  a/← d/→ 旋回  q/e 横移動  Esc 終了"

||| The words the player reads.
module LambdaCrawl.App.Text

import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Party

%default total

export
monsterName : MonsterKind -> String
monsterName Slime = "スライム"
monsterName GiantRat = "大ネズミ"
monsterName Kobold = "コボルド"
monsterName Skeleton = "骸骨兵"

export
className : Class -> String
className Fighter = "戦"
className Thief = "盗"
className Priest = "僧"
className Mage = "魔"

export
orderName : Order -> String
orderName Fight = "戦う"
orderName Parry = "防御"
orderName Cast = "呪文"

export
noteText : Note -> String
noteText Bumped = "壁にぶつかった。"
noteText ThroughDoor = "扉をくぐった。"
noteText (Encounter k n) = monsterName k ++ "が " ++ show n ++ " 体現れた！"
noteText (Hit a k d) = a ++ "が" ++ monsterName k ++ "に " ++ show d
noteText (Miss a k) = a ++ "の攻撃は外れた"
noteText (Bolt a k d) = a ++ "の炎の矢 " ++ monsterName k ++ "に " ++ show d
noteText (Heal a b d) = a ++ "の癒し " ++ b ++ "が " ++ show d ++ " 回復"
noteText (Slain k) = monsterName k ++ "を倒した"
noteText (FoeHit k a d) = monsterName k ++ "が" ++ a ++ "に " ++ show d
noteText (FoeMiss k a) = monsterName k ++ "の攻撃は外れた"
noteText (Fallen a) = a ++ "は倒れた…"
noteText Escaped = "うまく逃げ出した。"
noteText NoEscape = "逃げられなかった！"
noteText (Victory x g) = "勝利！ 経験 " ++ show x ++ " 金 " ++ show g
noteText (LevelUp a l) = a ++ "は Lv" ++ show l ++ " になった！"
noteText Wiped = "パーティは全滅した…"
noteText Rested = "入口で休み、傷を癒した。"
noteText NoRestHere = "ここでは休めない。入口へ戻ろう。"

export
dirName : Dir -> String
dirName North = "北"
dirName East = "東"
dirName South = "南"
dirName West = "西"

export
exploreGuide : String
exploreGuide = "w/s 前後  a/d 旋回  q/e 横移動  r 休息(入口)  Esc 終了"

export
defeatGuide : String
defeatGuide = "n 最初から  Esc 終了"

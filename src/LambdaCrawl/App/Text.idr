||| The words the player reads.
module LambdaCrawl.App.Text

import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Gear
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
monsterName Bat = "大コウモリ"
monsterName Zombie = "屍人"
monsterName Ogre = "オーガ"

export
gearName : GearKind -> String
gearName Dagger = "短剣"
gearName Mace = "戦槌"
gearName Sword = "鋼の剣"
gearName Leather = "革鎧"
gearName ChainMail = "鎖帷子"
gearName Cloak = "守りの外套"

export
itemName : Item -> String
itemName Potion = "回復薬"
itemName IronKey = "鉄の鍵"
itemName Orb = "古の宝珠"
itemName (Gear k) = gearName k

||| Floor 0 is the first floor below ground.
export
floorName : Nat -> String
floorName f = "地下" ++ show (S f) ++ "階"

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
noteText Unlocked = "鉄の鍵で扉を開けた。"
noteText LockedDoor = "鍵が掛かっている。"
noteText (TrapAvoided a) = a ++ "が罠に気づいて避けた。"
noteText TrapSprung = "罠だ！"
noteText (TrapHurt a d) = a ++ "に " ++ show d ++ " の傷"
noteText (Disarmed a) = a ++ "が宝箱の罠を外した。"
noteText (NeedleHurt a d) = "毒針が" ++ a ++ "に " ++ show d
noteText (FoundGold n) = show n ++ " G を見つけた。"
noteText (FoundItem i) = itemName i ++ "を手に入れた！"
noteText NothingHere = "何もない。"
noteText (Descended f) = floorName f ++ "へ下りた。"
noteText (Climbed f) = floorName f ++ "へ上った。"
noteText AtEntrance = "地上への出口だ。r で休める。"
noteText (UsedPotion a d) = "回復薬で" ++ a ++ "が " ++ show d ++ " 回復"
noteText NoPotion = "回復薬がない。"
noteText NoNeed = "傷ついた仲間はいない。"
noteText (Revived a) = a ++ "が生き返った！"
noteText (CannotAfford a n) = a ++ "の蘇生には " ++ show n ++ " G 要る。"
noteText Triumphed = "古の宝珠を持ち帰った！ 探索成功！"
noteText (Bought i) = itemName i ++ "を買った。"
noteText (TooPoor n) = "金が足りない（" ++ show n ++ " G）。"
noteText ShopIsAtEntrance = "店は入口にある。"
noteText (Equipped a k) = a ++ "は" ++ gearName k ++ "を装備した。"
noteText (CannotEquip a k) = a ++ "は" ++ gearName k ++ "を装備できない。"

export
dirName : Dir -> String
dirName North = "北"
dirName East = "東"
dirName South = "南"
dirName West = "西"

export
exploreGuide : String
exploreGuide = "w/s 前後 a/d 旋回 q/e 横 Enter 調べる u 薬 r 休む Esc 終了"

export
defeatGuide : String
defeatGuide = "n 最初から  Esc 終了"

||| The inventory in a few cells: counts of potions and keys, and the orb.
export
inventoryText : List Item -> String
inventoryText items =
  let potions = length (filter (== Potion) items)
      keys = length (filter (== IronKey) items)
  in (if potions > 0 then " 薬" ++ show potions else "")
     ++ (if keys > 0 then " 鍵" else "")
     ++ (if elem Orb items then " 宝珠" else "")

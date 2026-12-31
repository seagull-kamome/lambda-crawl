||| The Japanese catalogue.
module LambdaCrawl.App.Text.Ja

import LambdaCrawl.Core.Level
import Data.String
import LambdaCrawl.App.Config
import LambdaCrawl.App.Label
import LambdaCrawl.Core.Class
import LambdaCrawl.Core.Combat
import LambdaCrawl.Core.Dungeon
import LambdaCrawl.Core.Gear
import LambdaCrawl.Core.Geometry
import LambdaCrawl.Core.Monster
import LambdaCrawl.Core.Note
import LambdaCrawl.Core.Party
import LambdaCrawl.Core.Spell
import LambdaCrawl.Core.Race
import LambdaCrawl.Core.Quest
import LambdaCrawl.Core.Casino
import LambdaCrawl.Core.Clock
import LambdaCrawl.Render.Theme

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
monsterName Wraith = "亡霊"
monsterName TimeWraith = "時の亡者"
monsterName Automaton = "からくり兵"
monsterName CogSpider = "歯車蜘蛛"
monsterName Watchman = "衛兵"
monsterName Ghoul = "グール"
monsterName Werewolf = "人狼"
monsterName Troll = "トロル"
monsterName Salamander = "火蜥蜴"
monsterName DarkMage = "闇の魔術師"
monsterName Dragon = "魔竜"
monsterName Lizardman = "リザードマン"
monsterName Yeti = "イエティ"
monsterName Mummy = "ミイラ"
monsterName Golem = "ゴーレム"
monsterName DeathKnight = "黒騎士"
monsterName FireGiant = "炎の巨人"
monsterName Succubus = "サキュバス"
monsterName Incubus = "インキュバス"
monsterName RatKing = "ネズミの王"
monsterName DrownedCaptain = "沈んだ船長"
monsterName Pharaoh = "ファラオ"
monsterName LizardKing = "リザードの王"
monsterName YetiKing = "イエティの王"
monsterName IronColossus = "鉄の巨像"
monsterName SpringKeeper = "泉の主"
monsterName FrostKnight = "氷の黒騎士"
monsterName Archmage = "大魔術師"
monsterName FlameKing = "炎の王"

export
gearName : GearKind -> String
gearName Dagger = "短剣"
gearName Mace = "戦槌"
gearName Sword = "鋼の剣"
gearName Leather = "革鎧"
gearName ChainMail = "鎖帷子"
gearName Cloak = "守りの外套"
gearName FlameSword = "炎の剣"
gearName HolyMace = "聖なる鎚矛"
gearName Mithril = "ミスリルの鎖帷子"
gearName CoralMail = "珊瑚の鎧"
gearName RuneBlade = "ルーンの剣"
gearName SmallShield = "小盾"
gearName LargeShield = "大盾"
gearName MirrorShield = "鏡の盾"
gearName LeatherCap = "革の帽子"
gearName IronHelm = "鉄兜"
gearName MithrilHelm = "ミスリルの兜"
gearName OakStaff = "樫の杖"
gearName MageStaff = "魔導の杖"
gearName ThiefDagger = "盗賊の短剣"
gearName Katana = "刀"
gearName LordPlate = "君主の鎧"
gearName Shuriken = "手裏剣"
gearName CursedBlade = "呪いの剣"
gearName CursedMail = "呪いの鎧"

slotNoun : Slot -> String
slotNoun Hand = "武器"
slotNoun Body = "鎧"
slotNoun Arm = "盾"
slotNoun Head = "兜"

export
itemName : Item -> String
itemName Potion = "回復薬"
itemName Antidote = "解毒薬"
itemName Herb = "薬草"
itemName IronKey = "鉄の鍵"
itemName Orb = "古の宝珠"
itemName DragonFang = "竜の牙"
itemName (Gear k) = gearName k
itemName (Unknown k) = "？の" ++ slotNoun (slotOf k)
itemName ManaPotion = "魔力の薬"
itemName Restorative = "気付け薬"
itemName Elixir = "万能薬"
itemName GoldNeedle = "金の針"
itemName MapScroll = "地図の巻物"
itemName YouthPotion = "若返りの薬"
itemName BrassCog = "真鍮の歯車"
itemName FireFlask = "火炎瓶"
itemName SmokeBall = "煙玉"
itemName ReturnScroll = "帰還の巻物"

export
siteName : Site -> String
siteName Labyrinth = "古の迷宮"
siteName Temple = "砂の神殿"
siteName Sewer = "地下水道"
siteName Wreck = "沈没船"
siteName Tomb = "王墓"
siteName IceCave = "氷穴"
siteName Mine = "坑道"
siteName Shrine = "沼の祠"
siteName FrostKeep = "霜の砦"
siteName Castle = "古城"
siteName Volcano = "火山洞"
siteName Spring = "泉の洞窟"
siteName Manor = "からくり屋敷"
siteName Jail = "ラウルの牢屋"

export
facilityName : Facility -> String
facilityName Inn = "宿屋"
facilityName Shop = "商店"
facilityName Chapel = "寺院"
facilityName Tavern = "酒場"
facilityName Casino = "カジノ"
facilityName Den = "地下賭場"

classFull : Class -> String
classFull Fighter = "戦士"
classFull Thief = "盗賊"
classFull Priest = "僧侶"
classFull Mage = "魔術師"
classFull Samurai = "侍"
classFull Lord = "君主"
classFull Ninja = "忍者"
classFull Bishop = "司教"

raceJa : Race -> String
raceJa Human = "人間"
raceJa Elf = "エルフ"
raceJa Dwarf = "ドワーフ"
raceJa Gnome = "ノーム"
raceJa Hobbit = "ホビット"

abilityShortJa : Nat -> String
abilityShortJa 0 = "力"
abilityShortJa 1 = "知"
abilityShortJa 2 = "信"
abilityShortJa 3 = "生"
abilityShortJa 4 = "速"
abilityShortJa _ = "運"

||| What a class asks of the abilities, one word per ability it names.
needs : (Nat -> String) -> Class -> List String
needs name c =
  map (\(n, v) => name n ++ show v) (filter (\(_, v) => v > 3) (zip [0 .. 5] (abilityList (requirement c))))

abilityJa : Nat -> String
abilityJa 0 = "力"
abilityJa 1 = "知恵"
abilityJa 2 = "信仰"
abilityJa 3 = "生命力"
abilityJa 4 = "素早さ"
abilityJa _ = "運"

roomJa : Room -> String
roomJa Stables = "馬小屋"
roomJa Cot = "簡易寝台"
roomJa Shared = "相部屋"
roomJa Private = "個室"
roomJa Suite = "特別室"

restJa : Room -> String
restJa Stables = "SP だけ戻る"
restJa Cot = "HP 1/4 と SP"
restJa Shared = "HP 1/2 と SP"
restJa Private = "HP 3/4 と SP"
restJa Suite = "全快し、毒も消える"

slotJa : Slot -> String
slotJa Hand = "武器"
slotJa Body = "鎧"
slotJa Arm = "盾"
slotJa Head = "兜"

burgName : Burg -> String
burgName Linden = "リンデン"
burgName Mare = "マーレ"
burgName Sahal = "サハル"
burgName Nord = "ノルド"
burgName Karst = "カルスト"
burgName Garm = "ガルム"
burgName Selene = "セレネ"
burgName Raul = "ラウル"

shortJa : Quest -> String
shortJa RatHunt = "大ネズミ×10"
shortJa BoneHunt = "骸骨兵×8"
shortJa HerbGathering = "薬草×3"
shortJa LostCloak = "守りの外套"
shortJa DeepDescent = "迷宮 地下5階"
shortJa TrollHunt = "トロル×3"
shortJa AutomatonHunt = "からくり兵×4"
shortJa q = maybe "" (\b => "→" ++ burgName b) (deliverTo q)

questJa : Quest -> String
questJa RatHunt = "ネズミ退治"
questJa BoneHunt = "骸骨退治"
questJa HerbGathering = "薬草採取"
questJa LostCloak = "失せ物探し"
questJa DeepDescent = "深みへ"
questJa TrollHunt = "トロル退治"
questJa AutomatonHunt = "からくり退治"
questJa GoodsToMare = "雑貨の荷運び"
questJa BlanketsToNord = "毛布の荷運び"
questJa ElderLetter = "長老の手紙"
questJa FishToLinden = "干し魚の荷運び"
questJa SaltToKarst = "塩の荷運び"
questJa FisherNews = "漁師の便り"
questJa SpiceToLinden = "香辛料の荷運び"
questJa FruitToKarst = "果物の荷運び"
questJa StarChart = "星図の届け物"
questJa FursToLinden = "毛皮の荷運び"
questJa HunterMedicine = "狩人の薬"
questJa OreToSahal = "鉱石の荷運び"
questJa MithrilSample = "ミスリルの見本"
questJa WineToSelene = "葡萄酒の荷運び"
questJa SilkToGarm = "絹の荷運び"

goalJa : Quest -> String
goalJa RatHunt = "大ネズミを 10 匹倒す"
goalJa BoneHunt = "骸骨兵を 8 体倒す"
goalJa HerbGathering = "薬草を 3 束届ける"
goalJa LostCloak = "守りの外套を 1 つ届ける"
goalJa DeepDescent = "古の迷宮の地下 5 階に着く"
goalJa TrollHunt = "トロルを 3 体倒す"
goalJa AutomatonHunt = "からくり兵を 4 体倒す"
goalJa GoodsToMare = "マーレの酒場に届ける"
goalJa BlanketsToNord = "ノルドの酒場に届ける"
goalJa ElderLetter = "カルストの酒場に届ける"
goalJa FishToLinden = "リンデンの酒場に届ける"
goalJa SaltToKarst = "カルストの酒場に届ける"
goalJa FisherNews = "ノルドの酒場に届ける"
goalJa SpiceToLinden = "リンデンの酒場に届ける"
goalJa FruitToKarst = "カルストの酒場に届ける"
goalJa StarChart = "ノルドの酒場に届ける"
goalJa FursToLinden = "リンデンの酒場に届ける"
goalJa HunterMedicine = "サハルの酒場に届ける"
goalJa OreToSahal = "サハルの酒場に届ける"
goalJa MithrilSample = "マーレの酒場に届ける"
goalJa WineToSelene = "セレネの酒場に届ける"
goalJa SilkToGarm = "ガルムの酒場に届ける"

personJa : Person -> String
personJa Elder = "長老"
personJa Guard = "衛兵"
personJa Traveler = "旅人"
personJa Scholar = "学者"
personJa Fisher = "漁師"
personJa Sailor = "船乗り"
personJa Nomad = "遊牧民"
personJa Seer = "占い師"
personJa Hunter = "狩人"
personJa Smith = "鍛冶屋"
personJa Miner = "坑夫"
personJa Hermit = "隠者"

talkJa : Person -> Nat -> String
talkJa Elder 0 = "長老「迷宮の奥に魔竜が棲む。まずは地下 3 階の宝珠を探すのじゃ」"
talkJa Elder 1 = "長老「その宝珠こそ封印の鍵。地下 4 階の封印を解き、竜を討て」"
talkJa Elder _ = "長老「おお、竜の牙！ よくぞ戻った」"
talkJa Guard _ = "衛兵「鉄の鍵は迷宮の浅い階にあるらしい。封印は鍵では開かんぞ」"
talkJa Traveler _ = "旅人「南の砂漠の神殿には屍人がうろつく。毒消しを忘れずに」"
talkJa Scholar _ = "学者「竜の炎は前に立つ者を焼く。不死の者は聖なる光を恐れる」"
talkJa Fisher _ = "漁師「湖の向こう、南東の山あいにカルストという鉱山の町がある」"
talkJa Sailor _ = "船乗り「北の雪原のノルドへは、リンデンの森から北へ抜ける道があるぜ」"
talkJa Nomad _ = "遊牧民「サハルの店には炎の剣がある。砂漠の魔物には頼りになるぞ」"
talkJa Seer _ = "占い師「北の雪の町では、聖なる鎚矛が売られていると星が告げている」"
talkJa Hunter _ = "狩人「雪原の魔物は手ごわい。宿で休んでから出かけるといい」"
talkJa Smith _ = "鍛冶屋「ミスリルの鎧が欲しけりゃ、カルストまで足をのばしな」"
talkJa Miner _ = "坑夫「ここは最果ての町だ。帰り道は帰還の呪文に頼るといい」"
talkJa Hermit _ = "隠者「帰還の呪文は、最後に泊まった宿のある町へ帰してくれる」"

writingJa : Nat -> String
writingJa 0 = "ここより下に古き竜の眠りあり。宝珠なき者は引き返せ"
writingJa 1 = "鉄の扉は鉄の鍵を覚えている"
writingJa 2 = "宝珠は封じられし扉を開く唯一の光なり"
writingJa 3 = "封印の先に巣あり。竜は眠らず、退かず"
writingJa 4 = "竜の息は前に立つ三人を焼く。癒し手は後ろに"
writingJa 5 = "骸は聖なる光に焼かれる"
writingJa 6 = "町の下にも道は続く。水の流れを追え"
writingJa 7 = "この船は宝を積んだまま沈んだ"
writingJa 8 = "王の眠りを乱す者に呪いあれ。鍵なき者は宝に触れられぬ"
writingJa 9 = "氷の奥の白き獣は火を嫌う"
writingJa 10 = "掘りすぎた坑夫は、岩の巨人を目覚めさせた"
writingJa 11 = "沼の民は祠を守る。刃を向けるなら覚悟せよ"
writingJa 12 = "砦の主は死してなお、黒き鎧で門を守る"
writingJa 13 = "王の剣はルーンを刻まれ、最も深き部屋に眠る"
writingJa 14 = "炎の巨人は溶岩の底で、竜の目覚めを待つ"
writingJa 15 = "歯車の館に帰還の術は届かぬ。出たくば、からくりを解け"
writingJa 16 = "四つの床は時計の針の回るままに。始まりは北西の隅"
writingJa _ = ""

storyJa : Nat -> String
storyJa 0 = "町の古老いわく、古の迷宮の底で魔竜が目覚めつつあるという。"
storyJa 1 = "酒場で仲間を集め、迷宮の宝珠を探し、竜を討て。"
storyJa _ = "竜の牙を町へ持ち帰った者こそ、真の勇者と呼ばれよう。"

epilogueJa : Nat -> String
epilogueJa 0 = "魔竜は倒れ、"
epilogueJa 1 = "迷宮に静けさが戻った。"
epilogueJa 3 = "竜の牙を掲げた一行を、"
epilogueJa 4 = "町の人々は歓声で迎えた。"
epilogueJa 6 = "長老は言う。"
epilogueJa 7 = "「よくぞやり遂げた。"
epilogueJa 8 = "　お前たちの名は"
epilogueJa 9 = "　語り継がれよう」"
epilogueJa _ = ""


export
label : Label -> String
label (InnTitle g) = "宿屋  所持金 " ++ show g ++ " G"
label (StayFor r n) = roomJa r ++ "（" ++ (if n == 0 then "無料" else show n ++ " G") ++ "）  " ++ restJa r
label BuyEntry = "買う"
label SellEntry = "売る"
label (SellTitle g) = "何を売りますか？  所持金 " ++ show g ++ " G"
label NothingToSell = "（売れる物がない）"
label (TempleTitle g) = "寺院  所持金 " ++ show g ++ " G"
label (ReviveFor n) = "蘇生 " ++ show n ++ " G"
label (TreatFor n) = "治療 " ++ show n ++ " G"
label Healthy = "-"
label (CampTitle d) = "キャンプ  " ++ show d ++ " 日目"
label CampItems = "持ち物"
label CampSpells = "呪文"
label CampMembers = "仲間（ステータスと装備）"
label CampSleep = "野宿（一日休む）"
label CampBreak = "キャンプをたたむ"
label ItemKey = "i 道具"
label (BattleItemsTitle a) = a ++ "は何を使う？"
label (TakeOff k) = "外す（" ++ k ++ "）"
label (GearPickTitle a s) = a ++ "の" ++ slotJa s ++ "をどれに？"
label NoGearToUse = "（持ち物に替えられる物がない）"
label (TavernTitle p w) = "酒場  パーティ " ++ show p ++ " 人・控え " ++ show w ++ " 人"
label RecruitEntry = "仲間を作る"
label JoinEntry = "パーティに入れる"
label LeaveEntry = "パーティから外す"
label OrderEntry = "隊列（並び順）"
label (OrderTitle Nothing) = "誰を動かしますか？（前の 3 人が前列）"
label (OrderTitle (Just n)) = n ++ "をどこへ？（入れ替えます）"
label (RowMark True) = "前"
label (RowMark False) = "後"
label (ClassFull c) = classFull c
label QuestBoardEntry = "依頼の掲示板"
label ReportEntry = "依頼を報告する"
label (QuestBoardTitle n) = "依頼の掲示板（受けている依頼 " ++ show n ++ "/" ++ show questLimit ++ "）"
label QuestLogTitle = "依頼"
label CampQuests = "依頼"
label CampBook = "図鑑と記録"
label (BookTitle m n) = "魔物図鑑  " ++ show m ++ "/" ++ show n
label (TallyDays d s) = "日数 " ++ show d ++ "  歩数 " ++ show s
label (TallyFights b w f) = "戦闘 " ++ show b ++ "  勝ち " ++ show w ++ "  逃げた " ++ show f
label (TallySlain k f w g) = "撃破 " ++ show k ++ "  仲間の死 " ++ show f ++ "  全滅 " ++ show w ++ "  得た金 " ++ show g ++ " G"
label BookUnknown = "？？？"
label BookNext = "次のページへ"
label BookPrev = "前のページへ"
label (BookMet m s) = "出会った " ++ show m ++ " 回  倒した " ++ show s ++ " 体"
label (BookStats hp ac xp g) = "HP " ++ hp ++ "  AC " ++ show ac ++ "  経験値 " ++ show xp ++ "  金 " ++ show g
label (BookAttack h d s lo hi) = "命中 +" ++ show h ++ "  攻撃 " ++ d ++ "  素早さ " ++ show s ++ "  群れ " ++ show lo ++ "〜" ++ show hi ++ " 体"
label (BookHint n) = "あと " ++ show n ++ " 体倒すと、さらに分かります"
label (MonsterLore Slime) = "浅い階をはい回る、ぬめる塊。\n弱いが、大きな群れで現れることがある。"
label (MonsterLore GiantRat) = "地下水道にすむ大きなネズミ。\nすばしこく、群れで噛みついてくる。"
label (MonsterLore Bat) = "とてもすばしこい。\n噛まれると眠らされることがある（1/4）。"
label (MonsterLore Kobold) = "犬の顔をした小鬼。\n少しばかりの金を貯めこんでいる。"
label (MonsterLore Zombie) = "アンデッド。眠らず、聖なる力に弱い。\n動きはとても鈍い。"
label (MonsterLore Skeleton) = "アンデッド。眠らず、聖なる力に弱い。\n剣を手に、少ない数で現れる。"
label (MonsterLore Ghoul) = "夜になると現れる屍食い。\n日の出ているうちは出会わない。"
label (MonsterLore Watchman) = "堕落の街ラウルの衛兵。\nカジノの手入れで、二隊で襲ってくる。"
label (MonsterLore Lizardman) = "水辺の戦士。\n当たると毒を受けることがある（1/3）。"
label (MonsterLore Ogre) = "大柄な鬼。素早くはないが、\n一撃が重く、金も持っている。"
label (MonsterLore CogSpider) = "からくり屋敷の歯車仕掛けの蜘蛛。\nすばしこく、群れで動く。"
label (MonsterLore Wraith) = "アンデッド。眠らず、聖なる力に弱い。\n当たるとレベルを吸われることがある（1/4）。"
label (MonsterLore Mummy) = "アンデッド。眠らず、聖なる力に弱い。\n当たると麻痺することがある（1/4）。"
label (MonsterLore Salamander) = "火をまとう蜥蜴。ときどき前列に\n炎の息を吐く（1/3、2d4）。"
label (MonsterLore Yeti) = "雪原の大猿。ときどき前列に\n冷気の息を吐く（1/3、2d6）。"
label (MonsterLore DarkMage) = "半分ほどは呪文を使い、雷、\n眠りの霧、沈黙のどれかを放つ。"
label (MonsterLore Troll) = "傷が毎ラウンド 3 ずつふさがる。\n一気に倒さないと長引く。"
label (MonsterLore TimeWraith) = "アンデッド。眠らず、聖なる力に弱い。\n触れられると 12 歳老けることがある（1/3）。"
label (MonsterLore Werewolf) = "夜、深い所のある迷宮に現れる。\n素早く、一撃も重い。"
label (MonsterLore Automaton) = "からくり屋敷を守る機械の兵。\n守りが堅く、打たれ強い。"
label (MonsterLore Golem) = "石の巨人。忍者の一撃も効かない。\n視線で 1 人を石にすることがある（1/4）。"
label (MonsterLore DeathKnight) = "アンデッドの騎士。忍者の一撃も効かない。\nときどき 2 倍の一撃を振るう（1/5）。"
label (MonsterLore FireGiant) = "炎の巨人。ときどき前列に\n炎の息を吐く（1/3、3d6）。"
label (MonsterLore Succubus) = "泉の洞窟だけに出る夢魔。\n男の仲間への一撃は 3 倍の傷になる。"
label (MonsterLore Incubus) = "泉の洞窟だけに出る夢魔。\n女の仲間への一撃は 3 倍の傷になる。"
label (MonsterLore RatKing) = "地下水道の番人。大ネズミの王で、\n1 ラウンドに 2 回噛みつく。\n噛まれると毒（1/4）。"
label (MonsterLore DrownedCaptain) = "沈没船の番人。不死の船長で、\n1 ラウンドに 2 回動く。触れると麻痺（1/4）。"
label (MonsterLore Pharaoh) = "王墓の番人。不死の王で、\n1 ラウンドに 2 回動く。触れると麻痺（1/4）。"
label (MonsterLore LizardKing) = "沼の祠の番人。リザードマンの王で、\n1 ラウンドに 2 回動く。爪は毒（1/3）。"
label (MonsterLore YetiKing) = "氷穴の番人。1 ラウンドに 2 回動き、\nときどき前列に冷たい息を吐く（1/3、2d6）。"
label (MonsterLore IronColossus) = "坑道の番人。1 ラウンドに 2 回動き、\nときどき仲間を石に変える目を向ける（1/4）。"
label (MonsterLore SpringKeeper) = "泉の洞窟の番人。二体の夢魔が\n倒れると目を覚ます。1 ラウンドに 2 回動き、\n触れると 12 歳老ける（1/3）。"
label (MonsterLore FrostKnight) = "霜の砦の番人。不死の騎士で、\n1 ラウンドに 2 回動く。\nときどき 2 倍の一撃（1/5）。"
label (MonsterLore Archmage) = "古城の番人。1 ラウンドに 2 回動き、\n半分は眠り・沈黙・炎の矢の呪文を使う。"
label (MonsterLore FlameKing) = "火山洞の番人。1 ラウンドに 2 回動き、\nときどき前列に炎の息を吐く（1/3、3d6）。"
label (MonsterLore Dragon) = "巣に棲む魔竜。忍者の一撃も効かない。\n1 ラウンドに 2 回動き、ときどき前列に\n炎の息を吐く（1/3、2d8）。"
label NoQuests = "（受けている依頼はない）"
label (QuestName q) = questJa q
label (QuestGoalText q) = goalJa q
label (QuestPayText g x) = show g ++ " G  経験値 " ++ show x
label TakenMark = "（受けている）"
label (WaitMark n) = "（あと " ++ show n ++ " 日）"
label (QuestShort q) = shortJa q
label (DoneCount n) = "済んだ依頼 " ++ show n ++ " 件"
label DoneMark = "（済み）"
label (EpilogueLine n) = epilogueJa n
label RaceTitle = "種族は？"
label (RaceName r) = raceJa r
label SexTitle = "性別は？"
label FountainTitle = "誰が泉に入る？（性別が入れ替わる）"
label RiddleTitle = "謎かけの扉"
label (CasinoTitle g) = "カジノ（所持金 " ++ show g ++ " G）"
label SlotEntry = "スロット"
label PokerEntry = "ポーカー"
label RouletteEntry = "ルーレット"
label (StakeEntry n) = show n ++ " G 賭ける"
label (SlotTitle g) = "スロット（所持金 " ++ show g ++ " G）"
label (SlotTable 0) = "7x3 50倍  BARx3 20倍  BELx3 10倍"
label (SlotTable _) = "CHRx3 5倍  CHRx2 2倍"
label (PokerTitle g) = "ポーカー（所持金 " ++ show g ++ " G）"
label PokerTable1 = "RSF 250 SF 50 4K 25 FH 8 FL 5"
label PokerTable2 = "ST 4 3K 3 2P 2 J以上の1P 1"
label (HoldTitle n) = "残す札を選ぶ（賭け金 " ++ show n ++ " G）"
label NoHand = "札が配られていない"
label HeldMark = "残す"
label DrawEntry = "交換する"
label (RouletteTitle g) = "ルーレット（所持金 " ++ show g ++ " G）"
label (BetTitle n) = show n ++ " G をどこに賭ける？"
label (BetName 0) = "赤（2倍）"
label (BetName 1) = "黒（2倍）"
label (BetName 2) = "奇数（2倍）"
label (BetName 3) = "偶数（2倍）"
label (BetName _) = "1 つの数字（36倍）"
label NumberTitle = "数字は？（0〜36）"
label NumberGuide = "数字を打って Enter  BS 消す  Esc 閉じる"
label RaidGuide = "r 抵抗する  s 投降する  m 履歴"
label (DenTitle g) = "地下賭場（所持金 " ++ show g ++ " G）"
label DrinkEntry = "命がけの飲み比べ（参加料 50 G）"
label ArenaEntry = "闘技場（参加料 200 G）"
label TriggerEntry = "ロシアンルーレット（4 倍、1 日 1 回）"
label DrinkWhoTitle = "飲み比べに出るのは？"
label (VitShort v) = "生命力 " ++ show v
label (DrinkTitle a k p) = a ++ "  " ++ show k ++ " 杯  賞金 " ++ show p ++ " G"
label (MoreCup c p) = "もう一杯（倒れる確率 " ++ show c ++ "%、賞金 " ++ show p ++ " G）"
label (StopCup p) = "降りる（" ++ show p ++ " G 受け取る）"
label (FirstCup c) = "飲み始める（倒れる確率 " ++ show c ++ "%）"
label (ArenaTitle g) = "闘技場（所持金 " ++ show g ++ " G）"
label ArenaEnterEntry = "出場する（200 G、全員が戦える者に限る）"
label ArenaTable = "賞金 150 400 800 1500 3000 G（5 戦）"
label (ArenaBetween k p) = "第 " ++ show k ++ " 戦に勝った（賞金 " ++ show p ++ " G）"
label (ArenaNextEntry k) = "第 " ++ show k ++ " 戦へ"
label (ArenaQuitEntry p) = "降りる（" ++ show p ++ " G 受け取る）"
label TriggerWhoTitle = "引き金を引くのは？（1/6 で死ぬ）"
label TriggerStakeTitle = "いくら賭ける？（当たらなければ 4 倍）"
label (RiddleAsk 0 0) = "朝は四つ足、昼は二本足、"
label (RiddleAsk 0 1) = "夕べは三本足で歩くものは？"
label (RiddleChoice 0 0) = "獣"
label (RiddleChoice 0 1) = "人"
label (RiddleChoice 0 2) = "からくり兵"
label (RiddleChoice 0 3) = "蜘蛛"
label (RiddleAsk 1 0) = "歯は多いのに、"
label (RiddleAsk 1 1) = "何ひとつ噛まないものは？"
label (RiddleChoice 1 0) = "竜"
label (RiddleChoice 1 1) = "鼠"
label (RiddleChoice 1 2) = "歯車"
label (RiddleChoice 1 3) = "魔術師"
label (RiddleAsk 2 0) = "歩けば歩くほど、"
label (RiddleAsk 2 1) = "後ろに増えていくものは？"
label (RiddleChoice 2 0) = "影"
label (RiddleChoice 2 1) = "足跡"
label (RiddleChoice 2 2) = "金貨"
label (RiddleChoice 2 3) = "鍵"
label (RiddleAsk 3 0) = "入るのは易く、出るのは難い、"
label (RiddleAsk 3 1) = "鉄の家とは？"
label (RiddleChoice 3 0) = "宿屋"
label (RiddleChoice 3 1) = "寺院"
label (RiddleChoice 3 2) = "牢屋"
label (RiddleChoice 3 3) = "酒場"
label (RiddleAsk _ _) = ""
label (RiddleChoice _ _) = ""
label YouthTitle = "若返りの泉を飲むのは？（-10 歳・Lv-1）"
label RetireEntry = "引退"
label RetireWhoTitle = "引退するのは？（老い始めを過ぎた者）"
label (HeirTitle a) = a ++ "の跡継ぎの職業は？"
label (SexName Male) = "男性"
label (SexName Female) = "女性"
label (SexMark Male) = "男"
label (SexMark Female) = "女"
label (AgeYears n) = show n ++ "歳"
label (StatsTitle r n) = raceJa r ++ "  ボーナス残り " ++ show n ++ " 点"
label (AbilityName n) = abilityJa n
label ResetPoints = "割り振りを戻す"
label Reroll = "ボーナスを振り直す"
label Decide = "決める"
label (ClassNeed c) = "（" ++ unwords (needs abilityShortJa c) ++ "）"
label (AbilitiesLine a) =
  "力" ++ show a.str ++ " 知" ++ show a.iq ++ " 信" ++ show a.piety
  ++ " 生" ++ show a.vit ++ " 速" ++ show a.agi ++ " 運" ++ show a.luck
label ClassTitle = "職業は？"
label NameTitle = "名前は？（全角 3 文字・半角 6 文字まで）"
label NameGuide = "Enter 決定  BS 1 文字消す  Esc 閉じる"
label JoinTitle = "誰をパーティに入れますか？"
label NobodyWaiting = "（控えの仲間はいない）"
label LeaveTitle = "誰をパーティから外しますか？"
label ChangeEntry = "転職"
label AppraiseEntry = "鑑定"
label (AppraiseTitle g) = "何を鑑定しますか？  所持金 " ++ show g ++ " G"
label NothingToAppraise = "（正体の分からない品はない）"
label CampAppraise = "鑑定（司教）"
label BishopTitle = "司教は何を鑑定しますか？"
label (UncurseFor n) = "解呪 " ++ show n ++ " G"
label (UnstoneFor n) = "石化を解く " ++ show n ++ " G"
label SleepMark = " 眠"
label SilenceMark = " 黙"
label StoneMark = " 石"
label ChangeWhoTitle = "誰が転職しますか？"
label (ChangeToTitle a) = a ++ "の転職先（Lv1 から・呪文は残る）"
label DetailPickTitle = "誰を見ますか？"
label (DetailHead c l) = classFull c ++ "  レベル " ++ show l
label (DetailFight ac h d) = "AC " ++ show ac ++ "  命中 " ++ (if h >= 0 then "+" else "") ++ show h ++ "  ダメージ " ++ d
label (SlotLine s k) = slotJa s ++ " " ++ k
label (DetailXp x n) = "経験値 " ++ show x ++ "  次のレベルまで " ++ show (n `minus` x)
label (DetailStatus "") = "状態 良好"
label (DetailStatus m) = "状態" ++ m
label DetailSpells = "覚えた呪文"
label NoSpellsKnown = "（呪文は使えない）"
label DetailGuide = "BS 戻る  Esc 閉じる"
label HistoryTitle = "メッセージ履歴"
label HistoryGuide = "↑↓ 送る  Esc 閉じる"
label NoHistory = "（まだ何もない）"
label WidenTerminal = "端末を広げてください。"
label HelpTitle = "操作説明"
label HelpText = "w s ↑↓      前進・後退\na d ←→      左旋回・右旋回\nq e         横移動\nEnter x     調べる・施設に入る\nc           キャンプ（持ち物・呪文・仲間・隊列・依頼・図鑑・野宿）\nm           メッセージ履歴\no           設定\n戦闘中      f 戦う p 防御 c 呪文 i 道具 r 逃げる\n            BS 取り消し  v 仲間の詳細\nEsc         終了"

export
placeName : Place -> String
placeName Overworld = "地上"
placeName (Town b) = burgName b
placeName (Depth s n) = siteName s ++ " 地下" ++ show (S n) ++ "階"

export
className : Class -> String
className Fighter = "戦"
className Thief = "盗"
className Priest = "僧"
className Mage = "魔"
className Samurai = "侍"
className Lord = "君"
className Ninja = "忍"
className Bishop = "司"

export
spellName : Spell -> String
spellName FireBolt = "炎の矢"
spellName IronSkin = "鋼の皮膚"
spellName Sleep = "眠りの霧"
spellName Thunder = "雷撃"
spellName Return = "帰還"
spellName Heal = "癒し"
spellName Prayer = "守りの祈り"
spellName Cure = "治療"
spellName GreatHeal = "大いなる癒し"
spellName Blizzard = "吹雪"
spellName Raise = "蘇生"
spellName StoneCure = "石化解き"
spellName Clairvoyance = "透視"
spellName HolyLight = "聖光"
spellName DeepHeal = "深い癒し"
spellName HealCircle = "癒しの輪"
spellName FullHeal = "全快"
spellName FullCircle = "完全なる癒し"
spellName FlameLance = "炎の槍"
spellName Inferno = "業火"
spellName Meteor = "隕石"
spellName Weaken = "弱体"
spellName Haste = "加速"
spellName Bless = "祝福"
spellName Sanctuary = "結界"

export
orderName : Order -> String
orderName (Fight _) = "戦う"
orderName Parry = "防御"
orderName (Cast s _) = spellName s
orderName (UseItem i _) = itemName i

symbolText : Symbol -> String
symbolText Seven = "7"
symbolText Bar = "BAR"
symbolText Bell = "BEL"
symbolText Cherry = "CHR"
symbolText Blank = "---"

rankName : HandRank -> String
rankName NoHand = "役なし"
rankName JacksOrBetter = "J以上のワンペア"
rankName TwoPair = "ツーペア"
rankName ThreeOfAKind = "スリーカード"
rankName Straight = "ストレート"
rankName Flush = "フラッシュ"
rankName FullHouse = "フルハウス"
rankName FourOfAKind = "フォーカード"
rankName StraightFlush = "ストレートフラッシュ"
rankName RoyalFlush = "ロイヤルストレートフラッシュ"

pocketColour : Nat -> String
pocketColour Z = "緑"
pocketColour k = if elem k reds then "赤" else "黒"

export
noteText : Note -> String
noteText Bumped = "壁にぶつかった。"
noteText ThroughDoor = "扉をくぐった。"
noteText (Encounter [(k, n)]) = monsterName k ++ "が " ++ show n ++ " 体現れた！"
noteText (Encounter gs) = show (length gs) ++ " つの群れが現れた！"
noteText (Hit a k d) = a ++ "が" ++ monsterName k ++ "に " ++ show d ++ " のダメージ"
noteText (Miss a k) = a ++ "の攻撃は外れた"
noteText (SpellCast a s) = a ++ "は" ++ spellName s ++ "を唱えた"
noteText (FoeHurt k d) = monsterName k ++ "に " ++ show d ++ " のダメージ"
noteText (Healed a d) = a ++ "が " ++ show d ++ " 回復"
noteText (Warded a w) = a ++ "の AC が " ++ show w ++ " 上がった"
noteText (PartyWarded w) = "全員の AC が " ++ show w ++ " 上がった"
noteText (Slept k 0) = monsterName k ++ "は眠らなかった"
noteText (Slept k n) = monsterName k ++ "が " ++ show n ++ " 体眠った"
noteText (Poisoned a) = a ++ "は毒に冒された"
noteText (Paralyzed a) = a ++ "は麻痺した"
noteText (Cured a) = a ++ "は治った"
noteText Returned = "町へ戻った。"
noteText (Fizzled a) = a ++ "の呪文は空振りした"
noteText (CannotCast a s) = a ++ "は" ++ spellName s ++ "を唱えられない。"
noteText (Slain k) = monsterName k ++ "を倒した"
noteText (FoeHit k a d) = monsterName k ++ "が" ++ a ++ "に " ++ show d ++ " のダメージ"
noteText (FoeMiss k a) = monsterName k ++ "の攻撃は外れた"
noteText (Fallen a) = a ++ "は倒れた…"
noteText Escaped = "うまく逃げ出した。"
noteText NoEscape = "逃げられなかった！"
noteText (Victory x g) = "勝利！ 経験 " ++ show x ++ " 金 " ++ show g
noteText (LevelUp a l) = a ++ "は Lv" ++ show l ++ " になった！"
noteText (Grew a n) = a ++ "の" ++ abilityJa n ++ "が上がった。"
noteText (Withered a n) = a ++ "は老いて" ++ abilityJa n ++ "が衰えた。"
noteText (DiedOfAge a) = a ++ "は老衰で静かに息を引き取った……"
noteText (GoneForGood a) = a ++ "は天寿を全うした。もう戻らない。"
noteText TimeFlows = "部屋の砂時計が回り、皆が一年ぶん歳をとった。"
noteText (Retired a b) = a ++ "は引退し、" ++ b ++ "が跡を継いだ。"
noteText (NotOldEnough a) = a ++ "はまだ引退する歳ではない。"
noteText (Rejuvenated a n) = a ++ "は若返った！（" ++ show n ++ "歳）"
noteText (NoLevelToGive a) = a ++ "には泉に捧げるレベルがない。"
noteText GateShut = "鉄の格子戸が下りていて通れない。"
noteText CogDoorShut = "歯車の欠けた扉は動かない。歯車をはめる穴がある。"
noteText CogFitted = "真鍮の歯車をはめると、扉が軋みながら開いた。"
noteText RiddleDoorShut = "謎かけの扉だ。向かって Enter で答える。"
noteText RiddleSolved = "かちりと音がして、謎かけの扉が開いた。"
noteText RiddleWrong = "「違う」――扉の陰からからくり兵が現れた！"
noteText LeverPulled = "レバーを動かすと、どこかで格子戸の動く音がした。"
noteText PlatePressed = "床がかちりと沈んだ。"
noteText PlatesReset = "床ががたりと揺れ、沈んでいた床がすべて元に戻った。"
noteText PlatesDone = "最後の床が沈むと、どこかで格子戸の上がる音がした。"
noteText ShutIn = "背後で格子戸が落ちた！閉じ込められた。"
noteText ReturnJammed = "からくりの唸りが帰還の力を乱し、何も起きなかった。"
noteText (SlotStop ss n) = unwords (map symbolText ss) ++ (if n > 0 then "　" ++ show n ++ " G の当たり！" else "　はずれ。")
noteText (Dealt cs) = "配られた札：" ++ unwords (map cardText cs)
noteText (PokerShow cs r n) = unwords (map cardText cs) ++ "　" ++ rankName r ++ (if n > 0 then "、" ++ show n ++ " G の勝ち！" else "。")
noteText (WheelStop k n) = "玉は " ++ show k ++ "（" ++ pocketColour k ++ "）に入った。" ++ (if n > 0 then show n ++ " G の勝ち！" else "負け。")
noteText RaidCome = "衛兵の手入れだ！「全員動くな！」"
noteText (Imprisoned n) = "所持金 " ++ show n ++ " G を没収され、牢屋に放り込まれた。"
noteText FledTown = "衛兵を振り切り、ラウルの町から逃げ出した。"
noteText (BannedGate n) = "門番「お前たちは手配中だ。あと " ++ show n ++ " 日は通さん」"
noteText (Drank a k p) = a ++ "は " ++ show k ++ " 杯目を飲み干した。賞金 " ++ show p ++ " G。"
noteText (Collapsed a k d) = a ++ "は " ++ show k ++ " 杯目で" ++ (if d then "倒れ、そのまま息を引き取った……" else "ひっくり返った。")
noteText (DrinkPaid p) = "飲み比べの賞金 " ++ show p ++ " G を受け取った。"
noteText (Click a n) = "カチリ。" ++ a ++ "は生き残り、" ++ show n ++ " G を手にした。"
noteText (Shot a) = "轟音。" ++ a ++ "は倒れた……"
noteText (ArenaBout k) = "闘技場、第 " ++ show k ++ " 戦！"
noteText (ArenaWon k p) = "第 " ++ show k ++ " 戦に勝利！ 賞金は " ++ show p ++ " G になった。"
noteText (ArenaChampion p) = "5 戦全勝！ 闘技場の覇者として " ++ show p ++ " G を受け取った。"
noteText ArenaLost = "力尽き、闘技場から担ぎ出された。賞金は失われた。"
noteText ArenaLeft = "闘技場を去った。賞金は失われた。"
noteText (ArenaPaid p) = "闘技場の賞金 " ++ show p ++ " G を受け取った。"
noteText NotAllFit = "胴元「戦えない者を連れての出場はお断りだ」"
noteText RoundWon = "勝負あり！"
noteText PulledToday = "胴元「ルーレットは 1 日 1 回だ。また明日来な」"
noteText (Closed f) = facilityName f ++ "は閉まっている（" ++ (if f == Casino || f == Den then "夕方 5 時から朝 5 時まで" else "朝 5 時から夜 7 時まで") ++ "）。"
noteText (PhaseTurned Dawn) = "東の空が白んできた。"
noteText (PhaseTurned Day) = "すっかり日が昇った。"
noteText (PhaseTurned Dusk) = "日が傾き、空が茜に染まる。"
noteText (PhaseTurned Night) = "夜になった。魔物の気配が濃い。"
noteText (AgedByTouch a) = a ++ "は時の亡者に触れられ、一年ぶん老けた！"
noteText (Critical a k) = a ++ "は" ++ monsterName k ++ "の急所を突いた！"
noteText (ClassChanged a c) = a ++ "は" ++ classFull c ++ "になった。"
noteText (CurseStruck a k) = gearName k ++ "は呪われていた！ " ++ a ++ "は外せなくなった。"
noteText (StuckCursed a k) = a ++ "の" ++ gearName k ++ "は呪われていて外せない。"
noteText (Appraised k) = "正体が分かった。" ++ gearName k ++ "だ。"
noteText (AppraiseFailed a) = a ++ "には正体が分からなかった。"
noteText NoBishop = "鑑定できる司教がいない。"
noteText (Uncursed a) = "寺院が呪いを解いた。" ++ a ++ "の呪われた品は砕け散った。"
noteText Wiped = "パーティは全滅した…"
noteText Unlocked = "鉄の鍵で扉を開けた。"
noteText LockedDoor = "鍵が掛かっている。"
noteText SealedDoor = "不思議な封印が扉を閉ざしている。"
noteText (BarredDoor Men) = "「男のみ通るべし」と刻まれた扉は開かない。"
noteText (BarredDoor Women) = "「女のみ通るべし」と刻まれた扉は開かない。"
noteText (BarredDoor Young) = "「若き者のみ通るべし」と刻まれた扉は開かない。"
noteText (BarredDoor Elder) = "「老いた者のみ通るべし」と刻まれた扉は開かない。"
noteText (GateBarred Garm) = "門番「ここガルムは男の町だ。女連れは通せん」"
noteText (GateBarred Selene) = "門番「ここセレネは女の町。殿方はお引き取りを」"
noteText (GateBarred b) = burgName b ++ "の門は閉ざされている。"
noteText (Bathed a Male) = a ++ "は泉に身を沈め……男になって上がってきた！"
noteText (Bathed a Female) = a ++ "は泉に身を沈め……女になって上がってきた！"
noteText Unsealed = "古の宝珠が輝き、封印が解けた。"
noteText DragonRoars = "巣の奥で魔竜が目を覚ました！"
noteText (GuardianStands k) = monsterName k ++ "が行く手に立ちはだかった！"
noteText SpringSealed = "泉の主が眠っている。サキュバスとインキュバスを倒せば目を覚ますだろう。"
noteText SpringAwakens = "二体の夢魔が倒れた。泉の奥で泉の主が目を覚ました。"
noteText NoFleeing = "魔竜からは逃げられない！"
noteText (Breath k) = monsterName k ++ "が炎を吐いた！"
noteText (ColdBreath k) = monsterName k ++ "が冷気を吐いた！"
noteText Warped = "足元が光り、どこかへ飛ばされた！"
noteText FellThrough = "床が抜けた！ 下の階へ落ちた。"
noteText InDarkness = "真っ暗で何も見えない。"
noteText MapRevealed = "この階の地図が頭に浮かんだ。"
noteText (Chilled a d) = a ++ "は冷気で " ++ show d
noteText (FellAsleep a) = a ++ "は眠ってしまった"
noteText (Silenced a) = a ++ "は声を封じられた"
noteText (Petrified a) = a ++ "は石になった！"
noteText (Unpetrified a) = a ++ "の石化が解けた。"
noteText (Drained a l) = a ++ "はレベルを吸い取られた（Lv" ++ show l ++ "）"
noteText (SleepMist k) = monsterName k ++ "は眠りの霧を唱えた"
noteText (Gaze k) = monsterName k ++ "の目が光った"
noteText (DeadlyBlow k) = monsterName k ++ "が渾身の一撃を放った！"
noteText (Burned a d) = a ++ "は炎で " ++ show d
noteText (FoeBolt k a d) = monsterName k ++ "の炎の矢が" ++ a ++ "に " ++ show d
noteText (Regenerated k) = monsterName k ++ "の傷がふさがっていく"
noteText DragonSlain = "魔竜を倒した！ 竜の牙を手に入れた。"
noteText (Raised a) = a ++ "が生き返った。"
noteText (TrapAvoided a) = a ++ "が罠に気づいて避けた。"
noteText TrapSprung = "罠だ！"
noteText (TrapHurt a d) = a ++ "に " ++ show d ++ " の傷"
noteText (Disarmed a) = a ++ "が宝箱の罠を外した。"
noteText (NeedleHurt a d) = "毒針が" ++ a ++ "に " ++ show d
noteText (FoundGold n) = show n ++ " G を見つけた。"
noteText (FoundItem i) = itemName i ++ "を手に入れた！"
noteText NothingHere = "何もない。"
noteText (Entered Overworld) = "地上に出た。"
noteText (Entered p) = placeName p ++ "に入った。"
noteText (AtDoor f) = facilityName f ++ "の入口だ。Enter で入る。"
noteText (NotHere f) = "それは" ++ facilityName f ++ "でしかできない。"
noteText (Lodged r n) =
  roomJa r ++ "に泊まった（" ++ (if n == 0 then "無料" else show n ++ " G") ++ "）。"
  ++ (case r of
        Stables => "SP が戻った。"
        Suite => "傷がすっかり癒えた。"
        _ => "傷が少し癒えた。")
noteText (Treated a) = a ++ "の体が元に戻った。"
noteText (NoTreatment a) = a ++ "に治す所はない。"
noteText (Sold i n) = itemName i ++ "を " ++ show n ++ " G で売った。"
noteText (TookOff a k) = a ++ "は" ++ gearName k ++ "を外した。"
noteText (UsedAntidote a) = a ++ "は解毒薬を飲んだ。毒が消えた。"
noteText (NotPoisoned a) = a ++ "は毒に冒されていない。"
noteText (Recruited a) = a ++ "が酒場で仲間になった。"
noteText (Joined a) = a ++ "がパーティに加わった。"
noteText (LeftParty a) = a ++ "は酒場で待つことにした。"
noteText (Resisted a) = a ++ "は運よく逃れた"
noteText (Dodged a) = a ++ "は運よく罠を避けた。"
noteText (NotQualified c) = "その能力値では" ++ classFull c ++ "になれない。"
noteText (Story n) = storyJa n
noteText (QuestTaken q) = "依頼「" ++ questJa q ++ "」を受けた。"
noteText (QuestNotOffered q) = "依頼「" ++ questJa q ++ "」は受けられない。"
noteText QuestsFull = "依頼は " ++ show questLimit ++ " つまでしか受けられない。"
noteText (QuestProgress q n) = questJa q ++ " " ++ show n ++ "/" ++ show (questGoal q)
noteText (QuestDone q g x) = "依頼「" ++ questJa q ++ "」を果たした！ " ++ show g ++ " G と経験値 " ++ show x
noteText NoQuestDone = "報告できる依頼はない。"
noteText (AtPerson p) = personJa p ++ "がいる。（Enter で話す）"
noteText (Talk p n) = talkJa p n
noteText WritingHere = "壁に文字が刻まれている。（Enter で読む）"
noteText (Inscription n) = "碑文「" ++ writingJa n ++ "」"
noteText HerbsHere = "薬草が生えている。（Enter で摘む）"
noteText PickedHerb = "薬草を 1 束摘んだ。"
noteText HerbsGone = "ここの薬草は摘んだばかりだ。"
noteText (UsedHerb a d) = "薬草で" ++ a ++ "が " ++ show d ++ " 回復"
noteText BadName = "その名前は使えない。"
noteText (NameTaken a) = a ++ "という仲間はもういる。"
noteText TavernFull = "酒場はいっぱいだ（12 人まで）。"
noteText PartyFull = "パーティは 6 人までだ。"
noteText LastMember = "動ける仲間がいなくなってしまう。"
noteText (Camped d) = "野宿して一夜を明かした。" ++ show d ++ " 日目の朝だ。"
noteText (PoisonAche a) = a ++ "は毒で眠れず、体が弱った。"
noteText Ambushed = "夜中に魔物が襲ってきた！"
noteText InTown = "町の通りだ。建物の入口で Enter を押すと中に入れる。"
noteText (UsedPotion a d) = "回復薬で" ++ a ++ "が " ++ show d ++ " 回復"
noteText (UsedItem "" i) = itemName i ++ "を使った。"
noteText (UsedItem a i) = a ++ "は" ++ itemName i ++ "を使った。"
noteText (ItemGone a i) = a ++ "の" ++ itemName i ++ "は、もう残っていなかった。"
noteText (SpRestored a n) = a ++ "の SP が " ++ show n ++ " 戻った。"
noteText (NoneLeft i) = itemName i ++ "を持っていない。"
noteText (Unneeded a i) = a ++ "は" ++ itemName i ++ "を使わずにしまった。"
noteText (Weakened k) = monsterName k ++ "の守りが崩れた。"
noteText PartyHasted = "仲間の動きが速くなった。"
noteText PartyBlessed = "仲間に祝福が宿った。"
noteText Sanctified = "結界を張った。しばらく魔物が寄りつきにくい。"
noteText SanctuaryFaded = "結界が消えた。"
noteText NoPotion = "回復薬がない。"
noteText NoNeed = "傷ついた仲間はいない。"
noteText (Revived a) = a ++ "が生き返った！"
noteText (CannotAfford a n) = a ++ "の蘇生には " ++ show n ++ " G 要る。"
noteText Triumphed = "魔竜を討ち、竜の牙を持ち帰った！ 探索成功！"
noteText (Bought i) = itemName i ++ "を買った。"
noteText (TooPoor n) = "金が足りない（" ++ show n ++ " G）。"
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
exploreGuide = "w/s前後 a/d旋回 Enter調べる・入る cキャンプ m履歴 ?操作説明"

export
menuGuide : String
menuGuide = "数字 選ぶ  BS 戻る  Esc 閉じる"

export
shopTitle : Nat -> String
shopTitle gold = "町の店  所持金 " ++ show gold ++ " G"

export
itemsTitle : String
itemsTitle = "持ち物"

export
noItems : String
noItems = "（何も持っていない）"

export
giveTitle : Item -> String
giveTitle i = itemName i ++ "を誰に？"

export
casterTitle : String
casterTitle = "誰が唱えますか？"

export
spellsTitle : String -> String
spellsTitle who = who ++ "の呪文"

export
targetTitle : Spell -> String
targetTitle s = spellName s ++ "を誰に？"

export
noSpells : String
noSpells = "（いま唱えられる呪文はない）"

export
defeatGuide : String
defeatGuide = "n 最初から  m 履歴  Esc 終了"

||| The inventory in a few cells: counts of potions and keys, and the orb.
export
inventoryText : List Item -> String
inventoryText items =
  let potions = length (filter (== Potion) items)
      keys = length (filter (== IronKey) items)
  in (if potions > 0 then " 薬" ++ show potions else "")
     ++ (if keys > 0 then " 鍵" else "")
     ++ (if elem Orb items then " 宝珠" else "")
     ++ (if elem DragonFang items then " 竜の牙" else "")

export
place : Place -> Int -> Int -> String
place f x y = placeName f ++ "  位置 " ++ show x ++ "," ++ show y

export
heading : Dir -> Nat -> Nat -> Nat -> String
heading d steps day m = show day ++ "日目 " ++ clockText m ++ " " ++ dirName d ++ "向き 歩数 " ++ show steps

export
dead : String
dead = "死亡"

export
poisonMark : String
poisonMark = " 毒"

export
paralysisMark : String
paralysisMark = " 麻"

export
roundTitle : Nat -> String
roundTitle r = "第" ++ show r ++ "ラウンド"

export
groupLine : Nat -> MonsterKind -> Nat -> Nat -> String
groupLine i k n a = show i ++ " " ++ monsterName k ++ " ×" ++ show n ++ (if a > 0 then "（" ++ show a ++ " 体が眠り）" else "")

export
groupTitle : String
groupTitle = "どのグループを狙う？"

export
asksOrder : String -> String
asksOrder who = who ++ " の行動は？"

export
fightKey, parryKey, castKey, runKey, battleHelp : String
fightKey = "f 戦う"
parryKey = "p 防御"
castKey = "c 呪文"
runKey = "r 逃げる"
battleHelp = "BS 取消  ? 操作説明"

export
partyNames : List String
partyNames = ["アルド", "ベルカ", "ゴウ", "シオン", "ミラ", "ネロ"]

export
farewell : String
farewell = "迷宮を後にした。"

export
argError : ArgError -> String
argError (BadSeed s) = "--seed には 0 以上の整数を指定してください: " ++ s
argError (BadLang s) = "--lang には en か ja を指定してください: " ++ s
argError (BadColor s) = "--color には truecolor か 256 を指定してください: " ++ s
argError (UnknownArg s) = "知らないオプションです: " ++ s ++ "（使えるのは --seed N, --lang en|ja, --color truecolor|256, --new）"

export
optionsTitle : String
optionsTitle = "設定"

export
languageLabel : String
languageLabel = "言語 (Language)"

export
writeFailed : String -> String
writeFailed e = "書き込めませんでした: " ++ e

export
noTerminal : String -> String
noTerminal e = "端末を開けませんでした: " ++ e

||| The size of a terminal too small for the screen, and the size it needs.
export
terminalSize : (cols, rows, minCols, minRows : Int) -> String
terminalSize c r mc mr = "いまは " ++ show c ++ " x " ++ show r ++ " です。" ++ show mc ++ " x " ++ show mr ++ " 以上が必要です。"

export
langName : String
langName = "日本語"

export
saveUnreadable : String
saveUnreadable = "セーブを読めなかったので save.bak に残し、最初から始めます。"

export
colorLabel : String
colorLabel = "色 (Colours)"

export
colorName : ColorMode -> String
colorName TrueColor = "TrueColor"
colorName Ansi256 = "256 色"

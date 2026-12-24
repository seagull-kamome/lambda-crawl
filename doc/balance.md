# 釣り合いの測定

`tests/Balance.idr`（実行ファイル `lambda-crawl-balance`）は、各地の魔物とパーティを何百回も戦わせて、
どの場所がどのレベルでどれくらい手ごわいかを表にします。戦いはゲーム本体の `step` を通すので、
戦闘の規則、報酬、レベルアップはゲームと同じです。

```sh
idris2-rc2 --codegen rc2 --build lambda-crawl-balance.ipkg
./build/exec/lambda-crawl-balance 300    # 1 マスにつき 300 戦（数秒）
```

## 測り方

- パーティは新しいゲームと同じ 6 人（戦士 2、僧侶、盗賊、僧侶、魔術師）を、経験値を足して
  レベル 1〜12 に上げたものです。能力値の伸びとHPの目はレベルアップの乱数どおりです。
- 装備は 3 通りです。
  - 素手（bare）：新しいゲームのまま
  - リンデン（linden）：リンデンの店で買える剣・鎖帷子・小盾・革の帽子など（6 人分で 1590 G）
  - 店の最上（shops）：ほかの町の店で買える最上のもの（6 人分で 10530 G）
- 遭遇はその場所の遭遇表から `maybeEncounter` と同じ引き方で選びます（2 つ目の群れが 1/3、3 つ目がさらに 1/3）。
- 命令は単純です。僧侶は HP が半分を切った仲間がいれば回復の呪文、前列は先頭の群れを攻撃、
  後列の魔術師は攻撃の呪文、それ以外は防御です。眠りの呪文、道具、逃走は使いません。
- 表の「勝率 / HP 減」は、満タンから 1 戦したときの勝つ割合と、パーティの HP の合計から減った割合（%）です。
- 「連戦」は、休まずに戦い続けて誰かが倒れるまでの戦闘の数（30 戦で打ち切り、100 回の平均）です。
- 夜の魔物、罠、宝箱、野宿の襲撃は入れていません。実際の遊びより少し易しく出ます。

## 結果（素手、300 戦ずつ）

| 場所 | 魔物 | L1 | L3 | L5 | L8 | 1 戦の経験値（6 人の合計） | 1 戦の金 |
| --- | --- | --- | --- | --- | --- | --- | --- |
| Labyrinth B1 | Slime, GiantRat, Kobold, Skeleton | 99% / 9.7 | 100% / 3.3 | 100% / 0.8 | 100% / 0.0 | 35 | 15 |
| Labyrinth B2 | Kobold, Skeleton, Bat, Zombie | 98% / 13.9 | 100% / 5.0 | 100% / 1.7 | 100% / 0.1 | 49 | 16 |
| Labyrinth B3 | Skeleton, Bat, Zombie, Ogre | 93% / 23.4 | 100% / 5.7 | 100% / 2.6 | 100% / 0.3 | 61 | 26 |
| world | Slime, GiantRat, Bat, Kobold | 99% / 12.1 | 100% / 4.9 | 100% / 1.1 | 100% / 0.2 | 38 | 10 |
| Temple B1 | Kobold, Skeleton, Bat, Zombie | 96% / 15.8 | 100% / 5.0 | 100% / 1.2 | 100% / 0.1 | 46 | 14 |
| Temple B2 | Skeleton, Zombie, Ogre | 93% / 21.7 | 100% / 5.7 | 100% / 1.7 | 100% / 0.3 | 65 | 34 |
| Labyrinth B4 | Skeleton, Ogre, Wraith, Troll, Salamander | 74% / 41.3 | 99% / 10.7 | 100% / 6.0 | 100% / 1.3 | 83 | 36 |
| Labyrinth B5 | Wraith, Troll, Salamander, DarkMage | 67% / 46.8 | 96% / 16.4 | 100% / 6.6 | 100% / 1.4 | 103 | 50 |
| Sewer B1 | Slime, GiantRat, Bat | 99% / 12.4 | 100% / 4.8 | 100% / 1.5 | 100% / 0.2 | 40 | 7 |
| Sewer B2 | GiantRat, Kobold, Zombie | 97% / 16.3 | 100% / 4.6 | 100% / 1.1 | 100% / 0.0 | 43 | 14 |
| Wreck B1 | Zombie, Skeleton, Bat, Lizardman | 94% / 22.8 | 100% / 6.1 | 100% / 2.8 | 100% / 0.2 | 64 | 23 |
| Wreck B2 | Zombie, Lizardman, Wraith | 88% / 31.0 | 100% / 7.1 | 100% / 4.0 | 100% / 0.1 | 97 | 35 |
| Tomb B1 | Skeleton, Zombie, Mummy | 91% / 22.1 | 100% / 6.2 | 100% / 2.7 | 100% / 0.0 | 82 | 37 |
| Tomb B2 | Mummy, Wraith, Skeleton | 88% / 26.5 | 99% / 7.8 | 100% / 3.4 | 100% / 0.0 | 108 | 43 |
| IceCave B1 | Bat, Yeti, Wraith | 75% / 41.8 | 97% / 17.5 | 100% / 5.3 | 100% / 1.4 | 83 | 21 |
| IceCave B2 | Yeti, Troll, Wraith | 60% / 52.8 | 94% / 18.8 | 100% / 6.2 | 100% / 2.5 | 84 | 29 |
| Mine B1 | Kobold, Ogre, Golem | 90% / 22.3 | 99% / 6.1 | 100% / 3.1 | 100% / 0.9 | 93 | 48 |
| Mine B2 | Golem, Troll, Salamander | 55% / 54.3 | 96% / 15.7 | 99% / 8.0 | 100% / 2.5 | 80 | 33 |
| Shrine B1 | Lizardman, Zombie, Slime | 94% / 18.7 | 100% / 5.3 | 100% / 1.5 | 100% / 0.1 | 55 | 23 |
| Shrine B2 | Lizardman, Wraith, Ogre | 83% / 36.0 | 99% / 9.8 | 100% / 4.7 | 100% / 0.5 | 102 | 46 |
| FrostKeep B1 | Yeti, Skeleton, Wraith | 73% / 42.3 | 99% / 12.2 | 100% / 7.1 | 100% / 1.4 | 80 | 26 |
| FrostKeep B2 | Yeti, Wraith, DeathKnight | 50% / 62.8 | 91% / 26.7 | 99% / 12.0 | 100% / 2.0 | 80 | 31 |
| FrostKeep B3 | DeathKnight, Yeti, DarkMage | 49% / 61.4 | 89% / 27.7 | 99% / 12.2 | 100% / 2.3 | 77 | 51 |
| Castle B1 | Ogre, Skeleton, Golem | 86% / 23.3 | 99% / 6.1 | 100% / 2.9 | 100% / 0.5 | 91 | 48 |
| Castle B2 | Golem, DeathKnight, DarkMage | 57% / 47.9 | 92% / 19.6 | 98% / 8.5 | 100% / 1.3 | 97 | 60 |
| Castle B3 | DeathKnight, Golem, DarkMage | 60% / 44.5 | 87% / 24.2 | 98% / 8.2 | 100% / 1.2 | 103 | 62 |
| Volcano B1 | Salamander, Ogre, Troll | 62% / 52.5 | 94% / 18.8 | 100% / 6.7 | 100% / 2.0 | 76 | 37 |
| Volcano B2 | Salamander, FireGiant, Troll | 36% / 73.6 | 88% / 28.7 | 100% / 10.6 | 100% / 5.1 | 56 | 25 |
| Volcano B3 | FireGiant, Salamander, DarkMage | 44% / 66.1 | 89% / 26.1 | 100% / 10.0 | 100% / 5.1 | 80 | 49 |
| Spring B1 | Lizardman, Mummy, TimeWraith | 76% / 39.5 | 98% / 14.0 | 100% / 4.6 | 100% / 0.3 | 133 | 67 |
| Spring B2 | Mummy, TimeWraith, DarkMage | 79% / 34.7 | 97% / 11.7 | 100% / 4.9 | 100% / 0.2 | 158 | 94 |
| Manor B1 | CogSpider, Automaton, Golem | 66% / 44.0 | 96% / 12.0 | 98% / 8.3 | 100% / 1.7 | 129 | 57 |
| Manor B2 | Automaton, CogSpider, DarkMage | 69% / 45.6 | 99% / 12.1 | 100% / 6.5 | 100% / 1.2 | 139 | 76 |
| Manor B3 | Automaton, Golem, DeathKnight | 55% / 53.1 | 92% / 17.4 | 98% / 11.4 | 100% / 2.1 | 102 | 52 |
| Jail B1 | Watchman, Kobold, GiantRat | 85% / 32.8 | 100% / 8.3 | 100% / 2.8 | 100% / 0.3 | 58 | 32 |
| Jail B2 | Watchman, Skeleton, Zombie | 83% / 35.5 | 99% / 8.0 | 100% / 3.3 | 100% / 0.1 | 66 | 36 |
| Dragon | Dragon | 0% / 99.2 | 63% / 58.3 | 94% / 35.9 | 100% / 16.9 | 8 | 3 |

## 休まずに戦える数（リンデンの装備）

```
Labyrinth B1          L1 12.5  L2 20.0  L3 23.8  L4 29.7  L5 29.8  L6 30.0  L8 30.0  L10 30.0  L12 30.0
Labyrinth B2          L1 11.5  L2 13.7  L3 20.4  L4 27.2  L5 27.3  L6 28.4  L8 29.6  L10 29.5  L12 29.8
Labyrinth B3          L1 4.7  L2 8.4  L3 15.5  L4 24.3  L5 23.8  L6 26.1  L8 29.7  L10 29.0  L12 29.3
Labyrinth B4          L1 1.8  L2 2.5  L3 4.8  L4 11.7  L5 10.4  L6 13.2  L8 27.9  L10 29.5  L12 28.9
Labyrinth B5          L1 1.6  L2 2.4  L3 4.4  L4 9.2  L5 9.7  L6 11.8  L8 27.6  L10 29.2  L12 29.4
Sewer B1              L1 10.2  L2 20.5  L3 23.1  L4 24.7  L5 29.7  L6 29.6  L8 30.0  L10 30.0  L12 30.0
Sewer B2              L1 8.0  L2 15.5  L3 19.8  L4 22.0  L5 27.0  L6 27.5  L8 28.4  L10 29.4  L12 29.3
FrostKeep B3          L1 0.4  L2 1.1  L3 2.4  L4 4.1  L5 4.8  L6 6.6  L8 16.6  L10 23.2  L12 25.5
Castle B3             L1 1.4  L2 2.1  L3 3.5  L4 5.3  L5 7.8  L6 10.9  L8 15.2  L10 20.9  L12 22.4
Volcano B2            L1 0.4  L2 1.2  L3 2.4  L4 2.3  L5 5.4  L6 4.7  L8 8.6  L10 18.1  L12 20.7
Dragon                L1 0.0  L2 0.0  L3 0.8  L4 1.1  L5 2.6  L6 2.7  L8 4.7  L10 5.9  L12 11.7
Labyrinth B1          bare    1   99   0     0.1    9.7      35         15          [Slime, GiantRat, Kobold, Skeleton]
Labyrinth B1          bare    2   100  0     0.0    6.2      35         14          [Slime, GiantRat, Kobold, Skeleton]
Labyrinth B1          bare    3   100  0     0.0    3.3      37         15          [Slime, GiantRat, Kobold, Skeleton]
Labyrinth B1          bare    4   100  0     0.0    1.3      36         15          [Slime, GiantRat, Kobold, Skeleton]
Labyrinth B1          bare    5   100  0     0.0    0.8      35         15          [Slime, GiantRat, Kobold, Skeleton]
Labyrinth B1          bare    6   100  0     0.0    0.1      34         14          [Slime, GiantRat, Kobold, Skeleton]
```

## 分かったこと

1. **魔竜が弱すぎます。** リンデンの装備ならレベル 3 で 97% 勝ち、レベル 4 からは誰も倒れません。
   地下 5 階に着くころ（レベル 6〜8）には、1 戦で減る HP は 11〜17% で、休まずに同じ戦いを 3〜5 回続けられます。
   最後の敵としての重みがありません。
2. **レベル 6 を過ぎると、どこも 1 戦では負けなくなります。** 手ごわさは連戦の数でしか出ません。
   地方のダンジョン（霜の砦、古城、火山洞、からくり屋敷）でも、レベル 8 なら 10〜16 戦は休まずに戦えます。
3. **序盤は穏やかです。** 素手のレベル 1 でも地下水道では 99% 勝ち、10 戦ほど休まずに戦えます。
   金は 1 戦 7〜15 G なので、リンデンの装備をそろえるには 100 戦以上かかります。
4. **外の世界は場所で差が大きいです。** 南と南東の 3 地方（火蜥蜴、ゴーレム、炎の巨人）は、
   レベル 1 では 1 戦で 4 割近く負けます。迷い込んだときの怖さとしては筋が通っています。

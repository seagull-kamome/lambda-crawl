# lambda-crawl

Idris 2 と rc2 バックエンド、[termui](https://github.com/stefan-hoeck/idris2-termui)
で作る、Wizardry や Might and Magic 風の一人称 3D ダンジョン探索ゲームです。

現在は M1「歩ける迷路」の段階です。

- 1 フロア（10×9 マス）の固定マップを、半ブロック文字（`▀`）と TrueColor で
  一人称視点に描きます。1 セルに縦 2 画素を詰め、48×40 画素で 4 マス先まで
  見えます。
- 前進・後退・旋回・横移動ができ、壁にぶつかると知らせます。扉は通れます。
- 歩いたマスだけを表示するオートマップを、視点の横に出します。

## 構成

| ディレクトリ | 役割 |
| --- | --- |
| `src/LambdaCrawl/Core` | 純粋なゲームロジック。マップ、移動、視界（`viewBands`） |
| `src/LambdaCrawl/Render` | 純粋な描画。画素ごとの面の種類（`Raster`）、色（`Theme`）、オートマップ |
| `src/LambdaCrawl/App` | termui の update / view / subs。Canvas への書き込みは `Draw` だけ |
| `tests` | テスト。`tests/golden` に視点画像の ASCII 版の期待値 |

マップの書式は `src/LambdaCrawl/Core/Level.idr` の先頭のコメントにあります。

## ビルドと確認

隣に `idris2-rc-cg` があり、termui と rc2base がそこに導入済みである前提です。

```sh
./verify.sh                      # クリーンビルド、テスト、PTY スモークテスト
source ../idris2-rc-cg/env.sh
idris2-rc2 --codegen rc2 --build lambda-crawl.ipkg
./build/exec/lambda-crawl        # 80x24 以上、UTF-8 ロケールの端末で
```

## 操作

| キー | 動作 |
| --- | --- |
| `w` `↑` `8` | 前進 |
| `s` `↓` `2` `5` | 後退 |
| `a` `←` `7` / `d` `→` `9` | 左旋回 / 右旋回 |
| `q` `4` / `e` `6` | 左へ横移動 / 右へ横移動 |
| `Esc` `Ctrl-C` | 終了 |

## 今後の予定

1. M2 パーティと戦闘：キャラクター作成、ランダムエンカウント、ターン制のコマンド戦闘
2. M3 探索要素：複数フロア、階段、鍵付きの扉、罠、宝箱、アイテム、呪文
3. M4 仕上げ：セーブ、日本語・英語のメッセージ、TrueColor 非対応端末向けのテーマ

---
name: play-gif
description: README のプレイ動画 doc/play.gif を今の見た目で撮り直す手順。見た目を変えたマイルストーンの後や「プレイ動画を更新して」と頼まれたときに使う。
---

# README のプレイ動画（doc/play.gif）を撮り直す

序盤のプレイ（seed 20：リンデンを歩く → 酒場をのぞく → 地下水道へ降りる → 大ネズミの群れに勝つ）を
tmux で録画し、CJK 等幅フォントで描いて GIF にする。台本は `tools/play-gif.sh` にある。

## 道具

- tmux（このマシンにある）
- Pillow と gifsicle、CJK 等幅フォント（NotoSansMonoCJK-VF.otf.ttc）。どれも nix から取るので
  ~/projects の外（/nix/store）にある。**使う前にユーザーの許可を取る**こと。

場所の調べ方:

```sh
nix-shell -p "python3.withPackages (ps: [ ps.pillow ])" gifsicle noto-fonts-cjk-sans --run \
  'which python3 gifsicle; for d in $buildInputs $nativeBuildInputs; do find $d -iname "*Mono*CJK*"; done'
```

## 手順

ワークツリーの中で作業するとき、ガードが `nix-shell --run 'bash tools/play-gif.sh …'` や長い複合コマンドを
止める。上で調べた python3・gifsicle のフルパスを使い、`play-gif.sh` の中身を 1 つずつ別のコマンドで流す。

1. 今の master をビルドする（`./verify.sh` を通すと `build/exec/lambda-crawl` ができる）。
2. 録画する。`tools/rec.sh` が XDG を build/ の中に向けるので、本物の設定とセーブには触れない。
   ```sh
   rm -rf build/rec/play
   bash tools/rec.sh ./build/exec/lambda-crawl build/rec/play 20 <play-gif.sh と同じキー列>
   ```
3. 台本どおり進んだか確かめる。どの語も 1 コマ以上に出ていること:
   ```sh
   grep -la 酒場 build/rec/play/*.ans | wc -l   # 地下水道、大ネズミ、勝利も同様に
   ```
   出ない語があれば、町や迷宮の形が変わってキー列がずれている。`play-gif.sh` のキー列を直してから撮り直す。
4. GIF に描いて縮める:
   ```sh
   <python3> tools/rec2gif.py build/rec/play build/rec/play.gif <フォントのパス>
   <gifsicle> -O3 --colors 256 build/rec/play.gif -o doc/play.gif
   ```
   `--colors 256` は外さない。外すと 3D 画面の点描で色が多すぎ、コマごとの色表になって 1.5 倍ほど大きくなる。
5. 何コマか PNG に書き出して目で見る（Pillow で `Image.open(...).seek(n)` してから `convert('RGB').save(...)`）。
   全角の名前が HP バーの上で欠けていないか、新しい見た目（縁取り、HP バー、ログの色など）が写っているかを見る。
6. README の説明文（`doc/play.gif` の alt）がプレイ内容と合っているか確かめる。台本を変えたときだけ直す。
7. `doc/play.gif`（と直したツール）をコミットする。マージとプッシュはユーザーに頼まれてから。

## 目安

- 75 コマ前後、約 31 秒、800×480、0.8 MB 前後（M28 時点）。
- 大きく増えたら、色表の指定が抜けていないか、録画が長引いて同じ画面が続いていないかを見る。

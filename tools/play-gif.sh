#!/usr/bin/env bash
# play-gif.sh FONT : remake doc/play.gif, the opening play shown in README.md:
# walk through Linden, look into the tavern, go down to the sewers and win
# the first battle (seed 20).  Needs tmux, and Pillow and gifsicle on PATH
# (e.g. nix-shell -p "python3.withPackages (ps: [ ps.pillow ])" gifsicle);
# FONT is a monospaced CJK font such as NotoSansMonoCJK-VF.otf.ttc.
set -eu
tools/rec.sh ./build/exec/lambda-crawl build/rec/play 20 \
  w w w w d w w w a w w w w w d w Enter@1800 BSpace@500 \
  d w w w w w a w w d w w w Enter@1200 w w a w@1500 \
  f f p p p c@700 1@4000 \
  f f p p p c@700 1@4500
python3 tools/rec2gif.py build/rec/play build/rec/play.gif "$1"
gifsicle -O3 --colors 256 build/rec/play.gif -o doc/play.gif

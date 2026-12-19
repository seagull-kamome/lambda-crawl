#!/usr/bin/env bash
# rec.sh BIN OUTDIR SEED STEP... : play a fresh game in tmux (80x24, Japanese)
# while grabbing the screen every 80 ms into OUTDIR/<nanoseconds>.ans (ANSI
# colours kept); tools/rec2gif.py turns the grabs into a GIF.
# A STEP is KEY or KEY@MS: send KEY, then wait MS (default 300) ms.  KEY is a
# tmux key name (Enter, BSpace, Up, ...), literal text, or `-` to send
# nothing and just wait.  A save to start from may be given in REC_SAVE; then
# SEED is not passed (--seed starts a new game), so the save's own one is used.
# A config file (lang, color) may be given in REC_CONFIG.
set -u
bin=$1 out=$2 seed=$3
shift 3
work=$(pwd)/build/rec
sock=$work/tmux.sock
rm -rf "$work/xdg" "$out"
mkdir -p "$work/xdg/config" "$work/xdg/data/lambda-crawl" "$out"
seedarg="--seed $seed"
[ -n "${REC_SAVE:-}" ] && cp "$REC_SAVE" "$work/xdg/data/lambda-crawl/save" && seedarg=
mkdir -p "$work/xdg/config/lambda-crawl"
[ -n "${REC_CONFIG:-}" ] && cp "$REC_CONFIG" "$work/xdg/config/lambda-crawl/config"
tmux -S "$sock" kill-server 2>/dev/null
tmux -S "$sock" new-session -d -x 80 -y 24 \
  "env XDG_CONFIG_HOME=$work/xdg/config XDG_DATA_HOME=$work/xdg/data COLORTERM=truecolor LC_ALL=C.UTF-8 $bin $seedarg --lang ja"
tmux -S "$sock" set -s escape-time 0
sleep 0.5
( while tmux -S "$sock" capture-pane -e -p > "$out/grab" 2>/dev/null; do
    mv "$out/grab" "$out/$(date +%s%N).ans"
    sleep 0.08
  done ) &
grabber=$!
sleep 1.5
for step in "$@"; do
  key=${step%@*} ms=300
  [ "$key" != "$step" ] && ms=${step##*@}
  case "$key" in
    -) ;;
    Enter|Escape|BSpace|Up|Down|Left|Right|Space) tmux -S "$sock" send-keys "$key" ;;
    *) tmux -S "$sock" send-keys -l "$key" ;;
  esac
  sleep "$(awk "BEGIN { print $ms / 1000 }")"
done
tmux -S "$sock" kill-server
wait $grabber
rm -f "$out/grab"

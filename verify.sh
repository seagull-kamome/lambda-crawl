#!/usr/bin/env bash
# Build the game and the tests with the rc2 backend, run the tests, and
# smoke-test the executable on a PTY.
set -euo pipefail
# Resolve before the cd: the memory-capped re-exec below needs a path that
# still works from the project directory.
self="$(readlink -f "$0")"
cd "$(dirname "$self")"
# The game reads and writes its config and save under these; keep them
# inside the build directory for every run below.
export XDG_CONFIG_HOME="$PWD/build/xdg/config" XDG_DATA_HOME="$PWD/build/xdg/data"

# The rc2 compiler can grow large; keep it in a cgroup with a hard memory
# cap so a runaway build is killed instead of the desktop.  Override the
# size with VERIFY_MEMORY_MAX (systemd syntax, e.g. 4G).
if [ -z "${LAMBDA_CRAWL_VERIFY_SCOPED:-}" ]; then
  memory_max="${VERIFY_MEMORY_MAX:-4G}"
  export LAMBDA_CRAWL_VERIFY_SCOPED=1
  if command -v systemd-run >/dev/null 2>&1 \
     && systemd-run --user --scope --quiet \
          -p MemoryMax="$memory_max" -p MemorySwapMax=0 true >/dev/null 2>&1; then
    echo "== memory limit: $memory_max =="
    exec systemd-run --user --scope --quiet \
      -p MemoryMax="$memory_max" -p MemorySwapMax=0 "$self" "$@"
  fi
  echo "warning: systemd-run --user is unavailable; using a 4 GiB ulimit" >&2
  ulimit -v 4194304
fi

# The toolchain comes from the idris2-rc-cg checkout next to this one
# unless IDRIS2 names a compiler.  Sourcing env.sh even when some
# idris2-rc2 is already on PATH keeps a stale copy from winning.
if [ -z "${IDRIS2:-}" ]; then
  # shellcheck disable=SC1091
  source "${RC2_ENV:-../idris2-rc-cg/env.sh}"
fi
IDRIS2="${IDRIS2:-idris2-rc2}"
CG="${IDRIS2_CG:-rc2}"

# The test package has one source root; this link exposes the library
# modules to it without copying them.
ln -sfn ../src/LambdaCrawl tests/LambdaCrawl

echo "== clean =="
rm -rf build/ttc build/exec

echo "== build ($IDRIS2) =="
"$IDRIS2" --codegen "$CG" --build lambda-crawl.ipkg
test -x build/exec/lambda-crawl

echo "== tests =="
"$IDRIS2" --codegen "$CG" --build lambda-crawl-tests.ipkg
./build/exec/lambda-crawl-tests

echo "== balance table (a quick run) =="
# tests/Balance.idr fights every place's monsters with simple orders; a
# full run is `./build/exec/lambda-crawl-balance 300` (doc/balance.md).
"$IDRIS2" --codegen "$CG" --build lambda-crawl-balance.ipkg
./build/exec/lambda-crawl-balance 3 > build/balance.txt
grep -q '^Dragon ' build/balance.txt

echo "== PTY smoke =="
# rc2 programs need a UTF-8 locale.  A new game starts inside Linden's
# gate (10,14), facing north up a street six cells long; there are no
# encounters in the town.  Enter at the gate leads out to the world.
# smoke LOG SEED KEYS... : run the game, typing each KEYS argument after a
# short pause, then quit with Ctrl-C.
smoke() {
  local log=$1 seed=$2
  shift 2
  rm -f "$log"
  [ -n "${KEEP_XDG:-}" ] || rm -rf build/xdg
  local seedopt="--seed $seed"
  [ "$seed" = - ] && seedopt=""
  { sleep 1; for keys in "$@"; do printf '%s' "$keys"; sleep 0.3; done; printf '\003'; } \
    | COLORTERM="${SMOKE_COLORTERM-truecolor}" LC_ALL="${SMOKE_LOCALE:-C.UTF-8}" timeout 15 \
        script -qfec "stty cols 80 rows 24; ./build/exec/lambda-crawl $seedopt ${SMOKE_ARGS:-}" "$log" >/dev/null
}
fail=0
expect() {
  if grep -aq -- "$2" "$1"; then echo "ok: $3"
  else echo "FAIL: $3" >&2; fail=1; fi
}

# Walk north into the wall (a bump), turn, strafe.
log=build/smoke.typescript
SMOKE_ARGS="--lang ja" smoke "$log" 1 wwwwwww dqe
expect "$log" '▀' "first-person view drawn"
expect "$log" 'リンデン' "status shows the place"
expect "$log" '壁にぶつかった' "bump message after walking into a wall"
# termui writes only the cells that changed, so after the turn just '東'
# replaces '北' in the status line.
expect "$log" '東' "facing east after turning right"
expect "$log" '迷宮を後にした' "clean exit"
# Leave the town, walk past the two calm steps by the gate (north, then
# east twice), meet the slimes, then fight with the front row and parry
# with the back row until they are beaten.  The x after each round does
# nothing but skip the round's notes coming one at a time.
blog=build/smoke-battle.typescript
SMOKE_ARGS="--lang ja" smoke "$blog" 20 $'\r' w d w w fffppp x fffppp x fffppp x fffppp x
expect "$blog" '体現れた' "encounter past the gate"
expect "$blog" 'の行動は' "asks for orders"
expect "$blog" '勝利' "the battle is won"
expect "$blog" '迷宮を後にした' "clean exit after a battle"
# Walk to the shop's door (16,1), go in with Enter, close it with Esc
# (which must not quit), then walk into the wall.
slog=build/smoke-shop.typescript
# The empty argument is an extra pause, so the walk is not read as the
# rest of an escape sequence.
SMOKE_ARGS="--lang ja" smoke "$slog" 1 wwww d wwwwwwwww a wwwwwwww a www d w $'\r' $'\033' '' w
expect "$slog" '商店の入口' "the shop's door is announced"
expect "$slog" '町の店' "the shop opens in the town"
expect "$slog" '壁にぶつかった' "Esc closed the shop without quitting"
# English is the default.
elog=build/smoke-en.typescript
smoke "$elog" 1 wwwwwww
# Only changed cells are written, so the words arrive one by one.
expect "$elog" 'bump' "English by default"
expect "$elog" 'You leave the labyrinth' "English farewell"
# Switch to Japanese in the options; the next run reads it from the config.
olog=build/smoke-options.typescript
smoke "$olog" 1 o 1
expect "$olog" 'リンデン' "the options switch the language"
if grep -q '^lang = ja$' build/xdg/config/lambda-crawl/config 2>/dev/null; then
  echo "ok: the language is written to the config"
else echo "FAIL: the language is written to the config" >&2; fail=1; fi
KEEP_XDG=1 smoke "$olog" 1 w
expect "$olog" 'リンデン' "the config is read at start"
# Without TrueColor, every colour comes from the 256-colour palette.
clog=build/smoke-256.typescript
SMOKE_COLORTERM= smoke "$clog" 1 w
expect "$clog" ';5;' "256 colours without COLORTERM"
if grep -aq -e '38;2;' -e '48;2;' "$clog"; then echo "FAIL: no TrueColor without COLORTERM" >&2; fail=1
else echo "ok: no TrueColor without COLORTERM"; fi
expect "$log" '48;2;' "TrueColor with COLORTERM=truecolor"
# --lang is for this run only: switching the colours must not write it.
glog=build/smoke-lang-once.typescript
SMOKE_ARGS="--lang ja" smoke "$glog" 1 o 2
if grep -q '^lang = en$' build/xdg/config/lambda-crawl/config 2>/dev/null; then echo "ok: --lang is not written to the config"
else echo "FAIL: --lang is not written to the config" >&2; fail=1; fi
# Walk to the tavern's door (14,5) and make an elf mage named リナ: the
# bonus points (6 to 20) go to intelligence up to 18, the rest to luck; she is a woman.
tlog=build/smoke-tavern.typescript
SMOKE_ARGS="--lang ja" smoke "$tlog" 1 wwww d www a wwwww d w $'\r' 1 2 2 2 2 2 2 2 2 2 6 6 6 6 6 6 6 6 6 6 6 6 9 4 2 リナ $'\r'
expect "$tlog" 'リナが酒場で仲間になった' "a character is made at the tavern"
# A step is saved; the next run without a seed resumes there.  A broken
# save is reported and a new game begins.
rlog=build/smoke-resume.typescript
SMOKE_ARGS="--lang ja" smoke "$rlog" 1 w
KEEP_XDG=1 SMOKE_ARGS="--lang ja" smoke "$rlog" -
expect "$rlog" '10,13' "the next run resumes from the save"
echo broken > build/xdg/data/lambda-crawl/save
KEEP_XDG=1 SMOKE_ARGS="--lang ja" smoke "$rlog" -
expect "$rlog" 'セーブを読めなかった' "a broken save is reported"
if [ "$(cat build/xdg/data/lambda-crawl/save.bak 2>/dev/null)" = broken ]; then echo "ok: the broken save is kept as save.bak"
else echo "FAIL: the broken save is kept as save.bak" >&2; fail=1; fi
expect "$rlog" '10,14' "and a new game begins"
exit "$fail"

#!/usr/bin/env bash
# shoot.sh BIN SAVEDIR OUTDIR [COLOR]: start BIN from every save in SAVEDIR
# (see tools/scenes.py) and keep its first screen as OUTDIR/<name>.ans.
# COLOR (truecolor or 256) goes into the config when given.
set -u
bin=$1 saves=$2 out=$3 color=${4:-}
mkdir -p "$out" build/rec
if [ -n "$color" ]; then
  printf 'lang = ja\ncolor = %s\n' "$color" > build/rec/shoot-config
  export REC_CONFIG=build/rec/shoot-config
fi
for s in "$saves"/*.save; do
  name=$(basename "$s" .save)
  REC_SAVE=$s bash tools/rec.sh "$bin" build/rec/shot 1 -@900 > /dev/null 2>&1
  last=$(ls build/rec/shot | tail -1)
  cp "build/rec/shot/$last" "$out/$name.ans"
done
ls "$out" | wc -l

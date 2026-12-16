#!/bin/sh
# Trace every test file, snapshot file, help page and vignette, one R process
# per item, in parallel.
#
# run-all-traced.sh <Rscript> <library with gsDesign> <gsDesign source> <output dir> [replay script]
# Environment: JOBS (parallel processes, default 10), MODE (native or emulate_old).
set -eu
RSCRIPT=$1; LIB=$2; SRC=$3; OUT=$4; REPLAY=${5:-}
MODE=${MODE:-native}
HERE=$(cd "$(dirname "$0")" && pwd)
JOBS=${JOBS:-10}
mkdir -p "$OUT/tests" "$OUT/snapshot" "$OUT/examples" "$OUT/vignettes"
{
  for f in "$SRC"/tests/testit/test-*.R; do echo "tests $(basename "$f")"; done
  for f in "$SRC"/tests/snapshot/test-*.R "$SRC"/tests/snapshot/test-*.md; do echo "snapshot $(basename "$f")"; done
  for f in "$SRC"/man/*.Rd; do echo "examples $(basename "$f")"; done
  for f in "$SRC"/vignettes/*.Rmd; do echo "vignettes $(basename "$f")"; done
} > "$OUT/items.txt"
REPLAY_ARG=""
if [ -n "$REPLAY" ]; then REPLAY_ARG="--replay=$REPLAY"; fi
# shellcheck disable=SC2086
xargs -P "$JOBS" -L 1 sh -c '
  kind=$1; item=$2
  "'"$RSCRIPT"'" "'"$HERE"'/run-traced.R" --lib="'"$LIB"'" --src="'"$SRC"'" \
    --kind="$kind" --item="$item" --out="'"$OUT"'/$kind/$item.rds" --mode="'"$MODE"'" '"$REPLAY_ARG"' \
    > "'"$OUT"'/$kind/$item.log" 2>&1 || echo "FAILED $kind $item"
' sh < "$OUT/items.txt"
echo "done: $(find "$OUT" -name "*.rds" | wc -l) of $(wc -l < "$OUT/items.txt") items"

#!/usr/bin/env bash
# Usage: run.sh [trips=1|2] [samples>=3]. Every sample is a fresh process.
# Two trips per row help expose fixed startup overhead; use the same trip count
# on GNU Emacs and NeLisp. Alternate order each repetition to reduce order bias.
set -euo pipefail
HERE=$(cd "$(dirname "$0")" && pwd)
if [[ -n ${PROCREAD_REPO_ROOT:-} ]]; then
  ROOT=$(cd "$PROCREAD_REPO_ROOT" && pwd)
else
  ROOT=$(cd "$HERE/../.." && pwd)
fi
trips=${1:-1}
samples=${2:-3}
[[ $trips =~ ^[12]$ && $samples =~ ^[0-9]+$ ]]
(( samples >= 3 ))
ulimit -v 8388608
mkdir -p "$ROOT/.lane-tmp/home"
export HOME="$ROOT/.lane-tmp/home" LC_ALL=C GIT_CONFIG_NOSYSTEM=1 \
       GIT_CONFIG_GLOBAL=/dev/null
OUT=$(mktemp -d "$ROOT/.lane-tmp/procread1.XXXXXX")
trap 'rm -rf "$OUT"' EXIT
TMPDIR="$OUT/tmp"
mkdir -p "$TMPDIR"
export TMPDIR
python3 "$HERE/setup.py" "$OUT"
export PROCREAD_FIXTURE="$OUT/fixture/" \
       PROCREAD_STATUS_EXPECTED="$OUT/status.expected" \
       PROCREAD_PAYLOAD="$OUT/payload" PROCREAD_TRIPS="$trips" \
       PROCREAD_PROBE="$HERE/probe.el"
emacs=${PROCREAD_EMACS:-emacs-31.1}
binary=${PROCREAD_NELISP:-$ROOT/target/nelisp}
dump=${PROCREAD_DUMP:-$ROOT/build/nemacs-runtime.dump}
cpu=${PROCREAD_CPU:-30}
[[ $cpu == 30 || $cpu == 16 ]]
runner=(taskset -c "$cpu" timeout --signal=TERM --kill-after=5 120s)
for ((i=0; i<samples; i++)); do
  if (( i % 2 == 0 )); then order=(gnu nelisp); else order=(nelisp gnu); fi
  for engine in "${order[@]}"; do
    export PROCREAD_ENGINE="$engine" PROCREAD_SAMPLE="$((i+1))"
    if [[ $engine == gnu ]]; then
      command=("$emacs" -Q --batch -l "$HERE/probe.el")
    else
      command=("$binary" --cold-load-from "$dump" --eval
        '(progn (nemacs-runtime-dump-reinit) (load (getenv "PROCREAD_PROBE") nil t) (kill-emacs 0))')
    fi
    output=$("${runner[@]}" "${command[@]}" </dev/null)
    grep -q '^PROCREAD-DONE$' <<<"$output"
    [[ $(grep -c '^ROW ' <<<"$output") == 2 ]]
    printf '%s\n' "$output"
  done
done

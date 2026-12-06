#!/usr/bin/env bash
# Run from the repository root. G0_LIVE_MIB and G0_DEAD_MIB are payload MiB.
set -euo pipefail
if [[ $# != 2 ]]; then
    echo "Usage: $0 gnu|nelisp|trace OUTPUT_PREFIX" >&2
    exit 2
fi
mode=$1
out=$2
bench=$PWD/bench/gc-measure1
fresh=$(mktemp -d)
trap 'rm -rf "$fresh"' EXIT
unset EMACSLOADPATH NELISP_LOAD_PATH EMACS_SERVER_FILE
export NELISP_HOME=$PWD XDG_CONFIG_HOME=$fresh XDG_CACHE_HOME=$fresh XDG_DATA_HOME=$fresh
export G0_LIVE_MIB G0_DEAD_MIB
case "$mode" in
    gnu) command=("${EMACS:-emacs}" -Q --batch) ;;
    nelisp|trace)
        command=("$(realpath "${G0_BIN:-target/nelisp}")")
        if [[ ${G0_DUMP:-} != - ]]; then
            command+=(--cold-load-from "$(realpath "${G0_DUMP:-build/nemacs-runtime.dump}")"
                      --eval '(nemacs-runtime-dump-reinit)')
        fi
        if [[ $mode == trace ]]; then
            detail=()
            if [[ ${G0_SWEEP_DETAILS:-0} == 1 ]]; then detail=(--sweep-details); fi
            command=(python3 "$bench/trace.py" "${detail[@]}" "$out.jsonl" "${command[@]}")
        fi
        ;;
    *) exit 2 ;;
esac
ulimit -v 8388608
python3 "$bench/resources.py" "$out.resources" \
    timeout 300 taskset -c "${G0_CPU:-0}" env HOME="$fresh" "${command[@]}" \
    --load "$bench/heap.el" -f g0-heap-prepare -f g0-heap-collect \
    </dev/null >"$out.log" 2>"$out.err"
grep -q '^G0-HEAP ' "$out.log"

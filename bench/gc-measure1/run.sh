#!/usr/bin/env bash
# Run from the repository root, after building the reader and baking the dump.
set -euo pipefail
if [[ $# != 3 ]]; then
    echo "Usage: $0 plain|trace|census|parity ROW OUTPUT_PREFIX" >&2
    exit 2
fi
mode=$1
export G0_ROW=$2
out=$3
bench=$PWD/bench/gc-measure1
export NELISP_HOME=$PWD
export G0_GNU_LISP G0_EVIL G0_GOTO_CHG G0_CONFIG G0_ORG_FILE
: "${G0_GNU_LISP:?Set to the installed GNU Emacs 31.1 lisp directory}"
: "${G0_EVIL:?Set to the GNU-compiled Evil checkout}"
: "${G0_GOTO_CHG:?Set to the GNU-compiled goto-chg checkout}"
: "${G0_CONFIG:?Set to the generated config.el}"
: "${G0_ORG_FILE:?Set to the generated Org file}"
bin=$(realpath "${G0_BIN:-target/nelisp}")
dump=$(realpath "${G0_DUMP:-build/nemacs-runtime.dump}")
cpu=${G0_CPU:-0}
# Use an empty user directory and ignore ambient library/search overrides.
g0_home=$(mktemp -d)
trap 'rm -rf "$g0_home"' EXIT
unset EMACSLOADPATH NELISP_LOAD_PATH EMACS_SERVER_FILE
export XDG_CONFIG_HOME=$g0_home XDG_CACHE_HOME=$g0_home XDG_DATA_HOME=$g0_home
probe=(--eval '(nemacs-runtime-dump-reinit)')
case "$mode" in
    parity) probe+=(--load "$bench/parity.el" --eval 'nil') ;;
    plain|trace|census)
        probe+=(--eval '(setq load-path
                             (append (list (getenv "G0_EVIL")
                                           (getenv "G0_GOTO_CHG")
                                           (expand-file-name "org" (getenv "G0_GNU_LISP")))
                                     load-path))'
                --load "$PWD/bench/top-level-eval.el"
                --load "$bench/workloads.el" -f g0-run)
        ;;
    *) exit 2 ;;
esac
launcher=()
case "$mode" in
    trace) launcher=(python3 "$bench/trace.py" "$out.jsonl") ;;
    census) launcher=(python3 "$bench/trace.py" --census "$out.jsonl") ;;
esac
ulimit -v 8388608
timeout "${G0_TIMEOUT:-750}" taskset -c "$cpu" env HOME="$g0_home" \
    "${launcher[@]}" "$bin" --cold-load-from "$dump" "${probe[@]}" \
    </dev/null >"$out.log" 2>"$out.err"
if [[ $mode != parity ]]; then
    awk -v row="$G0_ROW" '$1 == "G0-END" && $2 == row { done++ } END { exit done != 1 }' "$out.log"
fi

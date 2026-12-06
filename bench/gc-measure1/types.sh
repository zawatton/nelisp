#!/usr/bin/env bash
# Run from repo root after compiling types.el with GNU 31.1.
set -euo pipefail
if [[ $# != 3 ]]; then
    echo "Usage: $0 gnu|nelisp trace|callgrind|plain OUTPUT_PREFIX" >&2
    exit 2
fi
runtime=$1
method=$2
out=$3
bench=$PWD/bench/gc-measure1
fresh=$(mktemp -d)
trap 'rm -rf "$fresh"' EXIT
unset EMACSLOADPATH NELISP_LOAD_PATH EMACS_SERVER_FILE
export NELISP_HOME=$PWD XDG_CONFIG_HOME=$fresh XDG_CACHE_HOME=$fresh XDG_DATA_HOME=$fresh
export G0_TYPE G0_COUNT G0_KEEP
: "${G0_TYPES_ELC:?Set the compiled types.elc path}"
gnu_trace=()
case "$runtime" in
    gnu)
        command=("$(command -v "${EMACS:-emacs}")" -Q --batch)
        gnu_trace=(--gnu)
        collect=garbage_collect
        ;;
    nelisp)
        command=("$(realpath "${G0_BIN:-target/nelisp}")"
                 --cold-load-from "$(realpath "${G0_DUMP:-build/nemacs-runtime.dump}")"
                 --eval '(nemacs-runtime-dump-reinit)')
        ;;
    *) exit 2 ;;
esac
case "$method" in
    plain) ;;
    trace) command=(python3 "$bench/trace.py" "${gnu_trace[@]}" "$out.jsonl" "${command[@]}") ;;
    callgrind)
        profiler=("${VALGRIND:-valgrind}" --tool=callgrind --dump-instr=yes
                  "--callgrind-out-file=$out.cg")
        if [[ $runtime == nelisp ]]; then
            : "${G0_CALLGRIND_PAYLOAD:?Set the path of the Callgrind client request blob}"
            export G0_CALLGRIND_PAYLOAD
            profiler+=(--instr-atstart=no)
        else
            profiler+=(--collect-atstart=no "--toggle-collect=$collect" "--dump-after=$collect")
        fi
        command=("${profiler[@]}" "${command[@]}")
        ;;
    *) exit 2 ;;
esac
measure=(-f g0-type-collect)
if [[ $method == callgrind && $runtime == nelisp ]]; then
    measure=(--load "$bench/callgrind.el" -f g0-callgrind-collect)
fi
ulimit -v 8388608
timeout "${G0_TIMEOUT:-240}" taskset -c "${G0_CPU:-0}" env HOME="$fresh" "${command[@]}" \
    --load "$G0_TYPES_ELC" -f g0-type-setup -f g0-type-collect -f g0-type-collect \
    -f g0-type-populate "${measure[@]}" </dev/null >"$out.log" 2>"$out.err"
test "$(awk '$1 == "G0-TYPE" { n++ } END { print n }' "$out.log")" = 3

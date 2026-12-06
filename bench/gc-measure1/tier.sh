#!/usr/bin/env bash
# Run from the repository root. Precompile tier.el with GNU Emacs 31.1.
set -euo pipefail
if [[ $# != 4 ]]; then
    echo "Usage: $0 gnu|nelisp top|byte control|cons OUTPUT_PREFIX" >&2
    exit 2
fi
runtime=$1
tier=$2
work=$3
out=$4
bench=$PWD/bench/gc-measure1
fresh=$(mktemp -d)
trap 'rm -rf "$fresh"' EXIT
unset EMACSLOADPATH NELISP_LOAD_PATH EMACS_SERVER_FILE
export NELISP_HOME=$PWD XDG_CONFIG_HOME=$fresh XDG_CACHE_HOME=$fresh XDG_DATA_HOME=$fresh
export G0_ITERATIONS G0_THRESHOLD G0_PERCENTAGE
command=()
gnu_trace=()
if [[ $runtime == nelisp ]]; then
    bin=$(realpath "${G0_BIN:-target/nelisp}")
    symbols=$(nm "$bin")
    for pair in STATS:nl_gc_stats UNTIL:nl_gc_until UNTIL_BASE:nl_gc_until_base \
        TYPED:nl_typed_alloc FLOAT:nl_float_state STRINGS:nl_strings_state POLICY:nl_gc_policy; do
        address=$(awk -v name="${pair#*:}" '$3 == name { print $1 }' <<<"$symbols")
        [[ $address =~ ^[0-9a-f]+$ ]]
        export "G0_${pair%:*}=$((16#$address))"
    done
    command=("$bin")
    if [[ ${G0_DUMP:-} != - ]]; then
        command+=(--cold-load-from "$(realpath "${G0_DUMP:-build/nemacs-runtime.dump}")"
                  --eval '(nemacs-runtime-dump-reinit)')
    fi
elif [[ $runtime == gnu ]]; then
    command=("${EMACS:-emacs}" -Q --batch)
    gnu_trace=(--gnu)
else
    exit 2
fi
if [[ ${G0_TIER_TRACE:-0} == 1 ]]; then
    command=(python3 "$bench/trace.py" "${gnu_trace[@]}" "$out.jsonl" "${command[@]}")
fi
case "$work" in
    cons) value='(cons g0-tier-i g0-tier-i)' ;;
    control) value=g0-tier-i ;;
    *) exit 2 ;;
esac
case "$tier" in
    byte)
        : "${G0_TIER_ELC:?Set to the GNU-compiled tier.elc}"
        source_file=$G0_TIER_ELC
        action=(-f "g0-tier-$work")
        ;;
    top)
        source_file=$bench/tier.el
        action=(--eval "(while (< g0-tier-i g0-tier-n)
                         (setq g0-tier-sink $value g0-tier-i (1+ g0-tier-i)))")
        ;;
    *) exit 2 ;;
esac
ulimit -v 8388608
python3 "$bench/resources.py" "$out.resources" \
    timeout 180 taskset -c "${G0_CPU:-0}" env HOME="$fresh" "${command[@]}" \
    --load "$source_file" --load "$bench/tier-probe.el" -f g0-tier-begin \
    "${action[@]}" -f g0-tier-end </dev/null >"$out.log" 2>"$out.err"
grep -q '^G0-TIER ' "$out.log"

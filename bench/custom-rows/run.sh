#!/usr/bin/env bash
# Run one checked workload in a fresh process. Set CUSTOM_ROWS_IR_DIR for profiles.
set -euo pipefail
cd "$(dirname "$0")/../.."
engine=${1:?expected gnu or nelisp}
row=${2:?expected cdv, cdr, cdf or cdl}
count=${3:?expected iteration count}
[[ $row =~ ^(cdv|cdr|cdf|cdl)$ && $count =~ ^[0-9]+$ ]]
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
export HOME="$work/home" TMPDIR="$work/tmp" LC_ALL=C
mkdir "$HOME" "$TMPDIR"
export CUSTOM_ROWS_FIXTURES="$work"
emacs=${SELFGATE_EMACS:-emacs-31.1}
driver=$PWD/bench/custom-rows/rows.el
if [[ $row == cdl ]]; then
    "$emacs" -Q --batch -l "$driver" \
        --eval '(custom-rows-generate (getenv "CUSTOM_ROWS_FIXTURES") '"$count"')'
fi
case $engine in
    gnu) command=("$emacs" -Q --batch -l "$driver" --eval "(custom-rows-run '$row $count)") ;;
    nelisp) command=(target/nelisp --cold-load-from build/nemacs-runtime.dump --eval
        "(progn (nemacs-runtime-dump-reinit) (load \"$driver\" nil t t) (custom-rows-run '$row $count) (kill-emacs 0))") ;;
    *) exit 2 ;;
esac
runner=(taskset -c "${CUSTOM_ROWS_CPU:-$(awk '/Cpus_allowed_list/ {split($2, a, /[-,]/); print a[1]}' /proc/self/status)}")
if [[ -n ${CUSTOM_ROWS_IR_DIR:-} ]]; then
    mkdir -p "$CUSTOM_ROWS_IR_DIR"
    case ${SELFGATE_IR_BACKEND:-callgrind} in
        pmc) runner+=(setarch "$(uname -m)" -R "${SELFGATE_PMCRUN:?}") ;;
        callgrind) runner+=(valgrind --tool=callgrind --compress-strings=no --compress-pos=no
            "--callgrind-out-file=$CUSTOM_ROWS_IR_DIR/$engine-$row-$count") ;;
        *) exit 2 ;;
    esac
fi
ulimit -v 8388608
output=$("${runner[@]}" "${command[@]}" </dev/null)
printf '%s\n' "$output" | grep "^CUSTOM-ROWS $row $count "

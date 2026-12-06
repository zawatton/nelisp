#!/usr/bin/env bash
# Run from the repository root with the environment described in run.sh.
# Inputs are per-role root directories containing matching reader and dump.
set -euo pipefail

if [[ $# != 4 ]]; then
    echo "Usage: $0 BASE_ROOT MARK_SWEEP_ROOT COMBINED_ROOT OUTPUT_DIR" >&2
    exit 2
fi
base=$(realpath "$1")
mark_sweep=$(realpath "$2")
combined=$(realpath "$3")
out=$(realpath -m "$4")
mkdir -p "$out"
bench=$PWD/bench/gc-measure1
export G0_CPU=${G0_CPU:-0} G0_THRESHOLD=800000 G0_PERCENTAGE=0.1
export G0_ITERATIONS=6000000 G0_TIER_TRACE=1
unset EMACSLOADPATH NELISP_LOAD_PATH EMACS_SERVER_FILE
ulimit -v 8388608

run_one() (
    local role=$1 row=$2 run=$3 reader_root mode=nelisp label
    case "$role" in
        base) reader_root=$base ;;
        mark-sweep) reader_root=$mark_sweep ;;
        combined) reader_root=$combined ;;
        gnu) reader_root=$base; mode=gnu ;;
    esac
    export G0_BIN="$reader_root/target/nelisp"
    export G0_DUMP="$reader_root/build/nemacs-runtime.dump"
    label="$out/$row-$role-$run"
    case "$row" in
        floor|floor-loaded)
            fresh=$(mktemp -d)
            trap 'rm -rf "$fresh"' EXIT
            export HOME=$fresh XDG_CONFIG_HOME=$fresh XDG_CACHE_HOME=$fresh
            export XDG_DATA_HOME=$fresh NELISP_HOME=$PWD
            if [[ $mode == gnu ]]; then
                launch=("${EMACS:-emacs}" -Q --batch)
            else
                launch=("$G0_BIN" --cold-load-from "$G0_DUMP" --eval '(nemacs-runtime-dump-reinit)')
            fi
            if [[ $row == floor-loaded ]]; then
                launch+=(--eval "(progn
                  (setq load-path
                        (append (list (getenv \"G0_EVIL\") (getenv \"G0_GOTO_CHG\")
                                      (expand-file-name \"org\" (getenv \"G0_GNU_LISP\")))
                                load-path))
                  (dolist (feature '(org evil))
                    (let ((file (locate-library (symbol-name feature))))
                      (unless (and file (string-suffix-p \".elc\" file))
                        (error \"Expected an .elc for %S, found %S\" feature file))
                      (require feature file))))")
            fi
            taskset -c "$G0_CPU" "${launch[@]}" --eval                 '(let ((before gc-elapsed) (count gcs-done)) (garbage-collect) (princ (format "G0-FLOOR %d %.9f\n" (- gcs-done count) (- gc-elapsed before))))'                 </dev/null >"$label.log" 2>"$label.err"
            grep -q '^G0-FLOOR 1 ' "$label.log"
            ;;
        cons6m) "$bench/tier.sh" "$mode" byte cons "$label" ;;
        heap-*)
            export G0_LIVE_MIB G0_DEAD_MIB
            IFS=- read -r _ G0_LIVE_MIB G0_DEAD_MIB <<<"$row"
            "$bench/heap.sh" "$mode" "$label"
            ;;
        idle-replay)
            fresh=$(mktemp -d)
            trap 'rm -rf "$fresh"' EXIT
            export HOME=$fresh XDG_CONFIG_HOME=$fresh XDG_CACHE_HOME=$fresh
            export XDG_DATA_HOME=$fresh NELISP_HOME=$PWD
            if [[ $mode == gnu ]]; then
                launch=("${EMACS:-emacs}" -Q --batch)
            else
                launch=("$G0_BIN" --cold-load-from "$G0_DUMP" --eval '(nemacs-runtime-dump-reinit)')
            fi
            python3 "$bench/resources.py" "$label.resources" timeout 300                 taskset -c "$G0_CPU" "${launch[@]}" --load "$bench/heap.el"                 --load "$bench/idle-replay.el" -f g0-idle-replay                 </dev/null >"$label.log" 2>"$label.err"
            grep -q '^G0-IDLE ' "$label.log"
            ;;
    esac
)

read -r -a workload_rows <<< "${G0_ROWS:-floor floor-loaded cons6m heap-1536-2560 heap-3072-1024 idle-replay}"
for ((run=1; run<=${G0_SAMPLES:-3}; ++run)); do
    if ((run % 2)); then
        roles=(base mark-sweep combined gnu)
    else
        roles=(gnu combined mark-sweep base)
    fi
    for row in "${workload_rows[@]}"; do
        for role in "${roles[@]}"; do
            rc=0
            run_one "$role" "$row" "$run" 2>>"$out/runner.err" || rc=$?
            printf '%s,%s,%d,%d\n' "$row" "$role" "$run" "$rc"
        done
    done
done

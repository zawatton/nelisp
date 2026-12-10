#!/usr/bin/env bash
# Exercise each ELN handler scenario in an isolated reader process.
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"
bin=$(realpath "${1:-target/nelisp}")
dump=$(realpath "${2:-build/nemacs-runtime.dump}")
repetitions=${3:-50}
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
export NELISP_ELN_HANDLER_TEST_UNIT="$work/handlers.eln"

run() {
    local mode=$1 directory=$2
    mkdir -p "$directory/home"
    HOME="$directory/home" NELISP_ELN_HANDLER_TEST_TMP="$directory" \
        NELISP_ELN_HANDLER_TEST_MODE="$mode" "$bin" --cold-load-from "$dump" \
        --eval "(progn (nemacs-runtime-dump-reinit) (load \"$root/test/standalone-eln-limple-handlers.el\" nil t t))" \
        >"$directory/result" 2>&1 || return
    rg -qx 'ELN-HANDLER-ELF-PASS' "$directory/result" || return
    if [[ $mode == fork ]]; then
        rg -qx 'ELN-HANDLER-FORK-CHILD' "$directory/result"
    fi
}

if ! run compile "$work/compile"; then
    cat "$work/compile/result"
    exit 1
fi
pids=()
read -r -a modes <<< "${NELISP_ELN_HANDLER_TEST_MODES:-condition catch cleanup nested fork owned}"
for mode in "${modes[@]}"; do
    (
        for ((i = 1; i <= repetitions; i++)); do
            directory="$work/$mode-$i"
            if ! run "$mode" "$directory"; then
                cat "$directory/result"
                exit 1
            fi
        done
        printf '%s %s/%s\n' "$mode" "$repetitions" "$repetitions"
    ) &
    pids+=("$!")
done
status=0
for pid in "${pids[@]}"; do
    wait "$pid" || status=1
done
exit "$status"

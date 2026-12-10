#!/bin/bash
# Run the wall-clock MAX-PAUSE row outside Callgrind. Optionally enforce
# a pause budget on NeLisp. Both runtimes use their stock GC settings.

set -euo pipefail
usage() {
  echo "usage: $0 NELISP DUMP EMACS-31.1 [--budget-ms MILLISECONDS]" >&2
  exit 2
}
[[ $# = 3 || $# = 5 ]] || usage
budget=${5:-}
if [[ $# = 5 ]]; then
  [[ $4 = --budget-ms && $budget =~ ^[1-9][0-9]{0,5}$ ]] || usage
fi

nelisp=$(realpath -e "$1") || exit 2
dump=$(realpath -e "$2") || exit 2
emacs=$(realpath -e "$(command -v "$3")") || exit 2
[[ -x $nelisp && -f $dump && -x $emacs ]] || usage
fixture=$(realpath "$(dirname "$0")/max-pause.el")
work=$(mktemp -d)
trap 'rm -rf -- "$work"' EXIT
cd "$work"
export LC_ALL=C

run() {
  local runtime=$1 row
  shift
  mkdir "$runtime" "$runtime/home" "$runtime/xdg"
  if ! (cd "$runtime" &&
        env HOME="$PWD/home" XDG_CONFIG_HOME="$PWD/xdg" MAX_PAUSE_FIXTURE="$fixture" \
            taskset -c "${SELFGATE_CPUS:-0}" timeout 600 "$@" </dev/null) \
       > "$runtime/out" 2> "$runtime/err"; then
    cat "$runtime/out" "$runtime/err" >&2
    echo "MAX-PAUSE $runtime failed to run" >&2
    return 2
  fi
  row=$(sed -n 's/^MAX-PAUSE //p' "$runtime/out")
  if [[ ! $row =~ ^commands=5000\ gc-threshold=[0-9]+\ gc-percentage=[0-9.eE+-]+\ gcs=([0-9]+)\ max-gc-us=([0-9]+)\ multi-gc-commands=[0-9]+\ command-p99-us=[0-9]+$ ]]; then
    cat "$runtime/out" "$runtime/err" >&2
    echo "MAX-PAUSE $runtime failed to report a complete sample" >&2
    return 2
  fi
  printf 'MAX-PAUSE runtime=%s %s\n' "$runtime" "$row"
  worst=${BASH_REMATCH[2]}
  if [[ ${BASH_REMATCH[1]} = 0 || $worst = 0 ]]; then
    echo "MAX-PAUSE $runtime recorded no timed collections" >&2
    return 2
  fi
}

run nelisp "$nelisp" --cold-load-from "$dump" --eval \
  '(progn (nemacs-runtime-dump-reinit) (load (getenv "MAX_PAUSE_FIXTURE") nil t t))'
nelisp_worst=$worst
run gnu "$emacs" -Q --batch -l "$fixture"

if [[ -n $budget ]]; then
  if (( nelisp_worst > budget * 1000 )); then
    echo "MAX-PAUSE FAIL max-gc-us=$nelisp_worst budget-ms=$budget"
    exit 1
  fi
  echo "MAX-PAUSE PASS max-gc-us=$nelisp_worst budget-ms=$budget"
fi

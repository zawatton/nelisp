#!/usr/bin/env bash
# Usage: loadpath-startup.sh prepare FIXTURE
#        loadpath-startup.sh {gnu|nelisp} FIXTURE
# Environment: EMACS, NELISP_BIN, NELISP_DUMP, LOADPATH_TIMEOUT.
set -euo pipefail
cd "$(dirname "$0")/../.."
mode=${1:?expected prepare, gnu or nelisp}
export LOADPATH_STARTUP_FIXTURE
LOADPATH_STARTUP_FIXTURE=$(realpath -m "${2:?expected a fixture directory}")
bench="$PWD/tools/bench/loadpath-startup.el"
emacs=${EMACS:-emacs-31.1}
deadline=${LOADPATH_TIMEOUT:-180}
run='(loadpath-startup-run (getenv "LOADPATH_STARTUP_FIXTURE"))'

case "$mode" in
  prepare)
    mkdir -p "$LOADPATH_STARTUP_FIXTURE"
    exec timeout "$deadline" "$emacs" -Q --batch -l "$bench" \
      --eval '(loadpath-startup-prepare (getenv "LOADPATH_STARTUP_FIXTURE"))'
    ;;
  gnu)
    exec timeout "$deadline" "$emacs" -Q --batch -l "$bench" --eval "$run"
    ;;
  nelisp)
    ulimit -v 8388608
    export NELISP_HOME="$PWD"
    exec timeout "$deadline" "${NELISP_BIN:-target/nelisp-dynamic}" \
      --cold-load-from "${NELISP_DUMP:-build/nemacs-runtime.dump}" \
      --eval "(progn (nemacs-runtime-dump-reinit) (load \"$bench\" nil t t t) $run (kill-emacs 0))"
    ;;
  *) printf 'Unknown mode %s\n' "$mode" >&2; exit 2 ;;
esac

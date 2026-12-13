#!/bin/bash
set -eu
ulimit -v 8388608
export JOURNAL="/tmp/orgfast/$2.org" MAPS="$3.maps"
case "$1" in
  nl) export STACK=1; set -- "$3" target/nelisp --cold-load-from build/nemacs-runtime.dump \
        --eval "(progn (nemacs-runtime-dump-reinit) (load \"$PWD/tools/orgfast/run.el\" nil t t) (study-run))" ;;
  *) set -- "$3" "$1" -Q --batch -l tools/orgfast/run.el -f study-run ;;
esac
prefix=$1
shift
timeout 1200 python3 tools/orgfast/sample.py "$@" > "$prefix.pc"
timeout 120 python3 tools/orgfast/symbols.py "$MAPS" < "$prefix.pc" > "$prefix.counts"

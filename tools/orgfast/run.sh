#!/bin/bash
set -eu
ulimit -v 8388608
export JOURNAL="/tmp/orgfast/$2.org"
case "$1" in
  nl) exec timeout 600 target/nelisp --cold-load-from build/nemacs-runtime.dump \
        --eval "(progn (nemacs-runtime-dump-reinit) (load \"$PWD/tools/orgfast/run.el\" nil t t) (study-run))" ;;
  *) exec timeout 600 "$1" -Q --batch -l tools/orgfast/run.el -f study-run ;;
esac

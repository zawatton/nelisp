#!/bin/bash
# ertd.sh TREE TESTFILE: host ERT, failing tests only
cd $1; L=""; for d in packages/*/src; do L="$L -L $d"; done
timeout 300 emacs --batch -Q -L lisp -L src -L scripts -L test -L packages/emacs-lib-core/test $L -l ert -l $2 -f ert-run-tests-batch-and-exit </dev/null 2>&1 | grep -a "^Ran\|^   FAILED\|^   passed.*unexp\|Cannot open\|rror:" | sort | uniq | head -${N:-20}

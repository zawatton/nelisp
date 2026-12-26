#!/bin/bash
# ert.sh TREE OUT JOBS LIST
export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608; cd $1; mkdir -p $2; export O=$2
one(){ b=$(basename $1 .el); timeout 150 emacs --batch -Q -L lisp -L src -L scripts -L test $(ls -d packages/*/src 2>/dev/null | sed 's/^/-L /') -l ert -l $1 -f ert-run-tests-batch-and-exit > $O/$b.log 2>&1; echo "$? $b $(grep -E '^Ran ' $O/$b.log | cut -c1-90)" > $O/$b.rc; }
export -f one; xargs -P $3 -I{} bash -c 'one {}' < $4

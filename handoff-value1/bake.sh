#!/bin/bash
export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608; cd $1; s=$(date +%s)
export HOME=$(mktemp -d)
make -f mk/emacs-lib.mk bake-runtime-dump NELISP_ROOT=. NELISP_BIN=target/nelisp EMACS="emacs --batch" > $2 2>&1; echo "BAKE-EXIT $? $(( $(date +%s)-s ))s" >> $2

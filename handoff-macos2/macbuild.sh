#!/bin/bash
# usage: macbuild.sh OUT LOG [TREE]
export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608
cd "${3:-/home/user/nelisp}"
start=$(date +%s)
NELISP_STANDALONE_JOBS=${JOBS:-4} NELISP_STANDALONE_TARGET=macos-aarch64 NELISP_STANDALONE_READER_OUTPUT=$1 emacs --batch -Q -L lisp -L src -L scripts --eval '(setq load-prefer-newer t backtrace-on-error-noninteractive nil)' -l nelisp-standalone-build -f nelisp-standalone-build-reader > $2 2>&1
echo "exit $? seconds $(( $(date +%s)-start ))" >> $2

#!/bin/bash
# build.sh TREE LOG [ENV...]
export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608
cd $1; L=$2; shift 2
s=$(date +%s); env "$@" make standalone-reader-dynamic NELISP_BUILD_EMACS=emacs NELISP_STANDALONE_FORCE_REBUILD=1 > $L 2>&1; echo "BUILD-EXIT $? $(( $(date +%s)-s ))s" >> $L

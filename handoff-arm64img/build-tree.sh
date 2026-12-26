#!/bin/bash
# b.sh TREE TARGET
export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs NELISP_STANDALONE_UNIT_CACHE_DIR=/root/uc; ulimit -v 8388608; cd /root/bt/$1
time make standalone-reader NELISP_BUILD_EMACS=emacs NELISP_STANDALONE_FORCE_REBUILD=1 NELISP_STANDALONE_TARGET=$2; echo "EXIT $?"

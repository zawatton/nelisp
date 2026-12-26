#!/bin/bash
cd /home/user/nelisp; export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608; mkdir -p /tmp/w/build
B=/tmp/w/build
time make -f mk/emacs-lib.mk NELISP_ROOT=. bake-runtime-dump NELISP_BIN=${BIN:-target/nelisp-dynamic} BUILD_DIR=$B NEMACS_BOOTSTRAP_BUNDLE=$B/nemacs-bootstrap.el NEMACS_RUNTIME_DUMP=$B/nemacs-runtime.dump >/tmp/w/bake.out 2>&1 || echo BAKE-FAILED; tail -3 /tmp/w/bake.out | cut -c1-200
ls -la $B/nemacs-runtime.dump

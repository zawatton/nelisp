#!/bin/bash
# n.sh FILE|EXPR : run in runtime dump
cd /home/user/nelisp; export NELISP_HOME=$PWD LANG=C.UTF-8 LC_ALL=C.UTF-8; ulimit -v 8388608
if [ -f "$1" ]; then F="(load \"$1\" nil t)"; else F="$1"; fi
exec timeout ${T:-60} target/nelisp-dynamic --cold-load-from build/net3.dump --eval "(progn (nemacs-runtime-dump-reinit) (load \"$PWD/packages/nelisp-process-adapter/src/nelisp-process-adapter.el\" nil t) (load \"$PWD/packages/emacs-lib-core/src/emacs-tls-ffi.el\" nil t) $L $F)" </dev/null

#!/bin/bash
# usage: run.sh FILE [load...]
export LC_ALL=${LO:-C.UTF-8} TZ=UTC NELISP_HOME=/home/user/nelisp NELISP_GNU_LISP=/home/user/nelisp/vendor/emacs-lisp HOME=/tmp/w/home
mkdir -p $HOME/.emacs.d
f=$1; shift; l=""
for x in "$@"; do l="$l (load \"$x\" nil t t)"; done
exec timeout 100 ${BIN:-/home/user/nelisp/target/nelisp} --cold-load-from ${DUMP:-/home/user/nelisp/build/nemacs-runtime.dump} --eval "(progn (nemacs-runtime-dump-reinit) $l (load \"$f\" nil t t t) (terpri) (kill-emacs 0))"

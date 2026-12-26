#!/bin/bash
# run.sh BUILD FORM: evaluate FORM in the runtime
export LANG=C.UTF-8 LC_ALL=C.UTF-8 NELISP_HOME=/home/user/nelisp NELISP_GNU_LISP=/home/user/nelisp/vendor/emacs-lisp; ulimit -v 8388608
cd /home/user/nelisp; timeout ${T:-50} /tmp/$1/nelisp --cold-load-from /tmp/$1/nemacs-runtime.dump --eval "(progn (nemacs-runtime-dump-reinit) $2)"

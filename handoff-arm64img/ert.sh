#!/bin/bash
# ert.sh FILE... : each file in its own Emacs, 4 at a time, failures only
export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608; cd /home/user/nelisp
printf '%s\n' "$@" | xargs -P4 -I{} sh -c 'n=$(basename {} .el); emacs -Q --batch -L lisp -L src -L scripts -L test --eval "(setq load-prefer-newer t)" -l {} -f ert-run-tests-batch-and-exit >/tmp/ert-$n.log 2>&1; echo "$n: $(grep -E "^Ran " /tmp/ert-$n.log)"; grep -E "^   FAILED|^Error|rror:" /tmp/ert-$n.log | head -8'

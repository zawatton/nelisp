#!/bin/bash
# run.sh ert SELECTOR | probe
W=/tmp/mt; cd /home/user/nelisp
S="(setq invocation-name \"emacs\" invocation-directory \"$W/src/\" emacs-module-probe-file \"$W/test/src/emacs-module-resources/probe.so\")"
S="(progn (load \"/tmp/pre.el\") (load \"/home/user/nelisp/packages/emacs-lib-core/src/emacs-cc-emacs-module-1.el\") $S)"; [ -n "$NOPRE" ] && S="(setq invocation-name \"emacs\" invocation-directory \"$W/src/\" emacs-module-probe-file \"$W/test/src/emacs-module-resources/probe.so\")"
if [ "$1" = probe ]; then exec timeout 120 bin/nemacs -batch -Q --eval "$S" -l test/emacs-module-probe.el
else exec timeout 200 bin/nemacs -batch -Q --eval "$S" -l ert -l $W/test/src/emacs-module-tests.el --eval "(ert-run-tests-batch-and-exit $1)"; fi

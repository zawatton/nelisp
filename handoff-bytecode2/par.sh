#!/bin/bash
# par.sh BUILD ROW...: run comparison rows on /tmp/BUILD, 4 at once
export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608
B=$1; shift; cd /home/user/nelisp
printf '%s\n' "$@" | xargs -P4 -I{} sh -c "mkdir -p /tmp/ev/{}; python3 tools/ai/selfgate/run-par-dump-rows.py --tag x --root . --binary /tmp/$B/nelisp --dump /tmp/$B/nemacs-runtime.dump --row {} --evidence /tmp/ev/{} 2>&1 | grep -v ^ROWS | cut -c1-300"

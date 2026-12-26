#!/bin/bash
# r.sh [-l SRC]... ROW...   rows in parallel (4 at a time)
cd /home/user/nelisp; export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608
ls_=(); while [ "$1" = -l ]; do ls_+=(--load-source "$2"); shift 2; done
printf '%s\n' "$@" | xargs -P4 -I{} sh -c 'timeout 170 python3 tools/ai/selfgate/run-par-dump-rows.py --tag {} --root . --binary target/nelisp-dynamic --dump build/net3.dump --row par-{} --evidence /tmp/ev/{} '"${ls_[*]}"' > /tmp/ev-{}.out 2>&1; echo "== {}: $(tail -1 /tmp/ev-{}.out | cut -c1-200)"'

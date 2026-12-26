#!/bin/bash
export LANG=C.UTF-8 LC_ALL=C.UTF-8; cd /home/user/nelisp; emacs --batch -Q -l test/par-$1.el > test/par-$1.gnu 2>/dev/null
mkdir -p /tmp/ev/g; python3 tools/ai/selfgate/run-par-dump-rows.py --tag g --root . --gnu --binary $(which emacs) --row par-$1 --evidence /tmp/ev/g | cut -c1-300

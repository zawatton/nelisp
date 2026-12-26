#!/bin/bash
# rows.sh NAME...: run par rows on the new image, 4 at a time
cd /home/user/nelisp; export BIN=${BIN:-target/nelisp-dynamic} DUMP=${DUMP:-/tmp/w/build/nemacs-runtime.dump} LS
printf '%s\n' "$@" | xargs -P4 -I{} sh -c 'python3 tools/ai/selfgate/run-par-dump-rows.py --tag {} --root . --binary $BIN --dump $DUMP $LS --row {} --evidence /tmp/w/ev | grep match='

#!/bin/bash
# gen.sh NAME...: write test/NAME.gnu from what GNU prints
cd /home/user/nelisp; a=""; for n in "$@"; do [ -e test/$n.gnu ] || : > test/$n.gnu; a="$a --row $n"; done
python3 tools/ai/selfgate/run-par-dump-rows.py --gnu --tag g$$ --root . --binary $(which emacs) $a --evidence /tmp/w/evg | grep -v "match="
for n in "$@"; do python3 - /tmp/w/evg/g$$/$n.out test/$n.gnu <<'P'
import sys
b=open(sys.argv[1],'rb').read(); assert b'NEMLSPAR-END' in b, sys.argv[1]+' incomplete'
b=b[:b.index(b'NEMLSPAR-END')].rstrip(b'\n')+b'\n'; open(sys.argv[2],'wb').write(b); print(sys.argv[2],b.count(b'\n'),len(b))
P
done

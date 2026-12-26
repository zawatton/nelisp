#!/bin/bash
# rows.sh TAG BINARY DUMP ROWFILE : the rows in 3 parallel parts, failing rows printed
cd /home/user/nelisp
for k in 0 1 2; do
 ( a=(); i=0; while read r; do [ $((i%3)) = $k ] && a+=(--row $r); i=$((i+1)); done < $4
   [ ${#a[@]} = 0 ] || timeout 560 python3 tools/ai/selfgate/run-par-dump-rows.py --tag $1$k --root . --binary $2 --dump $3 "${a[@]}" --evidence /tmp/ev/$1$k > /tmp/ev-$1$k.log 2>&1 ) &
done; wait
cat /tmp/ev-$1?.log

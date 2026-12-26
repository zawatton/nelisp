#!/bin/bash
# rd.sh NAME [LINES]: differing lines of a row's last run
python3 - "$@" <<'P'
import json,sys
n=sys.argv[1];L=int(sys.argv[2]) if len(sys.argv)>2 else 12
d=json.load(open(f'/tmp/w/ev/{n}/summary.json'))[n];a,e=d['actual'],d['expected']
b=[(x,y) for x,y in zip(e,a) if x!=y]; print(n,len(e),len(a),'differ',len(b))
for x,y in b[:L]: print('G',x[:260]);print('R',y[:260])
if not d['completed']: print(open(f'/tmp/w/ev/{n}/{n}.err').read()[:300])
P

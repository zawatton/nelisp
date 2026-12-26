cp /tmp/us-raw.txt /tmp/us-raw.el
cd /tmp; for s in mis2 mis; do :; done
python3 - <<'P'
import re
src=open('/tmp/mis.py').read().split("fam=Counter()")[0]
exec(src)
t=open('/tmp/us-raw.el').read()
fs=parse(t); defs=[f for f in fs if len(f)>2 and atom(f[0])=='defun' and f.quoted and f.end]
import bisect
starts=[d.start for d in defs]
from collections import Counter
C=Counter(); ex={}
for f in fs:
    if not(f and f.end): continue
    h=atom(f[0])
    k=None
    if h in('+','logior') and any(num(x) in(6,4,2) for x in f[1:]) and len(f)==3:
        k=(h,num(f[2]) if num(f[2]) is not None else num(f[1]))
        if num(f[1]) is None and num(f[2]) is None: k=None
    if h in ('nl_symobj_link',) : k=('x',0)
    if k and k[0]=='+' and k[1]==6 or k and k[0]=='logior':
        d=defs[bisect.bisect_right(starts,f.start)-1]
        C[atom(d[1])[:40],k,re.sub(r'\s+',' ',t[f.start:f.end])[:90]]+=1
for (a,b,c),n in sorted(C.items()): print(n,a,b,c)
P

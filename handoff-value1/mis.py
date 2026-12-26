import runpy,sys,re,os
from collections import Counter
os.chdir('/home/user/nelisp'); sys.argv=['x']
m=runpy.run_path('tools/value-layout/word-forms.py'); atom,num,parse,Form,ACCESS=m['atom'],m['num'],m['parse'],m['Form'],m['ACCESS']
WIDE=re.compile(r'(?:heap|ptr)-(?:read|write)-u64$')
def res(x):
    if isinstance(x,tuple): return (num(x) or 0)
    h=atom(x[0]) if x else None
    if h=='+': return sum(res(y) for y in x[1:])
    if h=='-' and len(x)>2: return res(x[1])-sum(res(y) for y in x[2:])
    return 0
from bisect import bisect_right
fam=Counter()
for name in m['paths']():
    t=open(name).read(); fs=parse(t); line=[0]+[k.end() for k in re.finditer('\n',t)]
    defs=[f for f in fs if len(f)>2 and atom(f[0])=='defun' and f.quoted and f.end]
    for d in defs:
        inner=[f for f in fs if d.start<f.start<d.end and f and f.end]
        rows=set(); bases=set()
        for f in inner:
            h=atom(f[0])
            if h and WIDE.match(h) and len(f)>=3:
                r=(res(f[1])+res(f[2]))%8
                if r: rows.add((f.start,f.end,'access',r))
                if atom(f[1]): bases.add(atom(f[1]))
        for f in inner:
            h=atom(f[0])
            v=None
            if len(f)==2 and h and isinstance(f[1],Form): v=(h,f[1])
            elif h=='setq' and len(f)==3 and isinstance(f[2],Form): v=(atom(f[1]),f[2])
            if v and v[0] in bases:
                e=v[1]
                while isinstance(e,Form) and e and atom(e[0])=='if' and len(e)==4:
                    if isinstance(e[2],Form) and res(e[2])%8: break
                    e=e[3]
                e2=e[2] if isinstance(e,Form) and e and atom(e[0])=='if' else e
                r=res(e2)%8
                if r and isinstance(e2,Form) and atom(e2[0]) in('+','-'): rows.add((e2.start,e2.end,'bind',r))
        for s,e,k,r in sorted(rows):
            print(f"{name}:{bisect_right(line,s)}\t{k}\t{r}\t{atom(d[1])}\t"+re.sub(r'\s+',' ',t[s:e])[:130]); fam[k,r]+=1
print(fam,file=sys.stderr)

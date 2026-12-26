import re
exec(open('/tmp/mis.py').read().split("fam=Counter()")[0])
# (+ SYM K ..)/(- SYM K): SYM word-like by any evidence in the defun, K misaligned
for name in m['paths']():
    t=open(name).read(); fs=parse(t); line=[0]+[k.end() for k in re.finditer('\n',t)]
    defs=[f for f in fs if len(f)>2 and atom(f[0])=='defun' and f.quoted and f.end]
    for d in defs:
        inner=[f for f in fs if d.start<f.start<d.end and f and f.end]
        ev=set()
        for f in inner:
            h=atom(f[0])
            if h in('vw-is','vw-isnt','vw-addr') and atom(f[2]): ev.add(atom(f[2]))
            if h and h.startswith(('ptr-','heap-')) and len(f)>2 and isinstance(f[2],Form) and f[2] and atom(f[2][0])=='vw-off': ev.add(atom(f[1]))
        for f in inner:
            h=atom(f[0])
            if h in('+','-') and len(f)>2 and atom(f[1]):
                r=res(f)%8; x=atom(f[1])
                w = x in ev
                if r in(2,4,6) and not INT.match(x) if (INT:=m['INT']) else 0:
                    print(f"{name.split('/')[-1]}:{bisect_right(line,f.start)}\t{'EV' if w else 'no'}\t{r}\t{atom(d[1])}\t"+re.sub(r'\s+',' ',t[f.start:f.end])[:110])
            elif h in('+','-') and len(f)>2 and isinstance(f[1],Form):
                r=res(f)%8
                hh=atom(f[1][0]) if f[1] else ''
                if r in(2,4,6) and hh and re.search('word|_w$|alloc|slot',hh) : print(f"{name.split('/')[-1]}:{bisect_right(line,f.start)}\tFORM\t{r}\t{atom(d[1])}\t"+re.sub(r'\s+',' ',t[f.start:f.end])[:110])

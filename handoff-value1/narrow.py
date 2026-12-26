exec(open('/tmp/mis.py').read().split("fam=Counter()")[0])
N=re.compile(r'(?:heap|ptr)-(?:read|write)-[us](8|16|32)$')
for name in m['paths']():
    t=open(name).read(); fs=parse(t); line=[0]+[k.end() for k in re.finditer('\n',t)]
    defs=[f for f in fs if len(f)>2 and atom(f[0])=='defun' and f.quoted and f.end]
    for d in defs:
        inner=[f for f in fs if d.start<f.start<d.end and f and f.end]
        ev=set()
        for f in inner:
            h=atom(f[0])
            if h in('vw-is','vw-isnt','vw-addr') and len(f)>2 and atom(f[2]): ev.add(atom(f[2]))
            if h and h.startswith(('ptr-','heap-')) and len(f)>2 and isinstance(f[2],Form) and f[2] and atom(f[2][0])=='vw-off': ev.add(atom(f[1]))
        for f in inner:
            h=atom(f[0])
            if h and N.match(h) and len(f)>2 and atom(f[1]) in ev and num(f[1]) is None:
                r=(res(f[2]))%8
                print(f"{name.split('/')[-1]}:{bisect_right(line,f.start)}\t{r}\t{atom(d[1])}\t"+re.sub(r'\s+',' ',t[f.start:f.end])[:100])

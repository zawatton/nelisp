exec(open('/tmp/mis.py').read().split("fam=Counter()")[0])
# every remaining (logand X 7|6|3|1) and every (= V 2|4|6) where V is let-bound to a logand
for name in m['paths']():
    t=open(name).read(); fs=parse(t); line=[0]+[k.end() for k in re.finditer('\n',t)]
    defs=[f for f in fs if len(f)>2 and atom(f[0])=='defun' and f.quoted and f.end]
    seen=set()
    for d in defs:
        for f in fs:
            if d.start<f.start<d.end and f.end and f and atom(f[0])=='logand' and len(f)==3 and num(f[2]) in (7,6,-8,-7) and f.start not in seen:
                seen.add(f.start); l=bisect_right(line,f.start)
                print(f"{name.split('/')[-1]}:{l}\t{atom(d[1])}\t"+t.split('\n')[l-1].strip()[:120])

import numpy as np,sys,subprocess,bisect
from collections import Counter,defaultdict
sy=[]
for l in subprocess.check_output(['readelf','-Ws','target/nelisp'],text=True).splitlines():
    p=l.split()
    if len(p)>=8 and p[0].endswith(':') and p[1].startswith('0'):
        a=int(p[1],16)
        if a>=0x400000: sy.append((a,p[7]))
sy=sorted(set(sy)); ad=[a for a,_ in sy]; st=set(ad)
print(len(sy), [ (hex(a),n) for a,n in sy if a>=0x3f90d00][:30])
for f in sys.argv[1:]:
    d=np.fromfile(f,dtype='<u8',count=__import__('os').path.getsize(f)//8)
    lo,hi=0x401c00,0x3f91368
    idx=np.nonzero((d>=lo)&(d<hi))[0]
    c=Counter()
    ex=defaultdict(list)
    for i in idx.tolist():
        v=int(d[i])
        for t in (0,2,4,6,1):
            if v-t in st:
                n=sy[bisect.bisect_right(ad,v-t)-1][1]; c[(n,t)]+=1; ex[(n,t)].append(hex(i*8)); break
    print(f,sum(c.values()),len(c)); print([(k,n,ex[k][0]) for k,n in c.most_common(60)])

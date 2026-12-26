import numpy as np,sys
from collections import Counter
d=np.fromfile(sys.argv[1],dtype='<u8',count=__import__('os').path.getsize(sys.argv[1])//8)
lo,hi=0x400000,0x3f91368
m=(d>=lo)&(d<hi); idx=np.nonzero(m)[0]
print('words',len(d),'in binary range',len(idx), 'in rw/bss', int(((d>=0x31e5000)&(d<hi)).sum()))
v=d[idx]
c=Counter(v.tolist()); print([(hex(a),n) for a,n in c.most_common(25)])
rw=idx[(v>=0x31e5000)]
print([(hex(int(i)*8),hex(int(d[i]))) for i in rw[:20]])
t=idx[(v>=0x401c00)&(v<0x31e5000)&(v%8==0)]
print(len(t))

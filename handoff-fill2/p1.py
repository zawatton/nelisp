#!/usr/bin/env python3
# p1.py OP [N] [self|incl|callers:SYM|callees:SYM]; env P=profile dir, WHO
import sys,re,collections,subprocess,bisect,os,pickle
op=sys.argv[1]; top=int(sys.argv[2]) if len(sys.argv)>2 else 40; mode=sys.argv[3] if len(sys.argv)>3 else 'self'
S=os.environ['S'];P=os.environ.get('P',S+'/base');who=os.environ.get('WHO','nl');BIN=os.environ['BIN']
N=10 if op in ('canonically-space-region','fill-delete-newlines','fill-region-as-paragraph','fill-paragraph','fill-region','fill-individual','do-auto-fill','comment-fill','fill-context-prefix') else 200
ids={}
for l in open(S+'/ids.new'):
    m=re.search(r'\(([^ (]+) (\d+)',l); ids[m[2]]=m[1]
syms=[]
if who=='nl':
    for l in subprocess.run(['nm',BIN],capture_output=True,text=True).stdout.splitlines():
        p=l.split()
        if len(p)==3 and p[1] in 'tTwW': syms.append((int(p[0],16),p[2]))
    syms.sort(); A=[s[0] for s in syms]
def nm2(s):
    m=re.match(r'nc_(d_)?(\d+)$',s)
    return f"{s}<{ids[m[2]]}>" if m and m[2] in ids else s
def res(n):
    m=re.match(r"0x([0-9a-f]+)(('\d+)?)$",n)
    if not m or not syms: return n
    a=int(m[1],16); i=bisect.bisect(A,a)-1
    if i<0 or a>0x2900000: return n
    off=a-syms[i][0]
    return nm2(syms[i][1])+(f'+{off:x}' if off else '')+m[2]
names={};fn=cf=None;c=collections.Counter();calls=collections.Counter();skip=0;inc=collections.Counter();ed=collections.Counter();en=collections.Counter()
def nm(s):
    m=re.match(r'\((\d+)\)(?: (.*))?',s)
    if m[2] is not None: names[m[1]]=res(m[2])
    return names[m[1]]
for l in open(f'{P}/{op}.{who}.cg',errors='replace'):
    if l.startswith('fn='): fn=nm(l[3:].rstrip())
    elif l.startswith('cfn='): cf=nm(l[4:].rstrip())
    elif l.startswith('calls='): k=int(l[6:].split()[0]); calls[cf]+=k; en[fn,cf]+=k; skip=1
    elif l[:1] in '0123456789+-*':
        q=l.split()
        if len(q)>1:
            if skip: skip=0; inc[cf]+=int(q[1]); ed[fn,cf]+=int(q[1])
            else: c[fn]+=int(q[1])
t=sum(c.values()); print('total/op',t//N)
if mode=='self': s=c;n=calls
elif mode=='incl': s=inc;n=calls
elif mode=='lisp': s={k:v for k,v in inc.items() if '<' in k and not k.startswith('nc_d')};n=calls
else:
    w,x=mode.split(':'); i=1 if w=='callers' else 0
    s={k[1-i]:v for k,v in ed.items() if x in k[i]}; n={k[1-i]:v for k,v in en.items() if x in k[i]}
cum=0
for k,v in sorted(s.items(),key=lambda x:-x[1])[:top]:
    cum+=v; print(f'{v/N:10.0f} {100*v/t:5.1f}% {100*cum/t:5.1f}% n={n.get(k,0)/N:8.1f} {k}')

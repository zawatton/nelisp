# rank Lisp-level primitive calls of OP on GNU by runtime cost from a table
import subprocess,sys,re,os
op,tab=sys.argv[1:3]; S=os.environ['S']
t={}
for l in open(tab):
    p=l.split('\t')
    if len(p)>3 and p[1].strip('-').isdigit(): t[p[0]]=(int(p[1]),int(p[2]))
c={}
for who in ("exec_byte_code","funcall_subr","call0","call1","call2"):
    r=subprocess.run(['python3',S+'/p1.py',op,'4000','callees:'+who],env=dict(os.environ,WHO='gnu'),capture_output=True,text=True).stdout
    for l in r.splitlines()[1:]:
        m=re.match(r"\s*(\d+).*n=\s*([\d.]+) F([a-z_0-9]+)",l)
        if m: k=m[3].replace('_','-'); a=c.get(k,[0,0]); a[0]+=float(m[2]); a[1]+=int(m[1]); c[k]=a
al={'pos-bol':'line-beginning-position','make-marker':'set-marker','string-equal':'equal','symbol-value':'point','previous-char':'following-char','bobp':'eobp'}
rows=[]
for k,(n,ir) in c.items():
    if k in('funcall','apply'): continue
    q=t.get(k) or t.get(al.get(k,''))
    rows.append(((n*q[1]) if q else -1,k,n,ir/n if n else 0,q[1] if q else None))
rows.sort(reverse=True); print('sum est',sum(r[0] for r in rows if r[0]>0),'calls',sum(r[2] for r in rows))
for r in rows: print(f'{r[0]:9.0f} n={r[2]:6.1f} gnu={r[3]:8.0f} nl={r[4]} {r[1]}')

#!/bin/bash
# bdiff.sh BUILD ROW [OP...]: value-level differences of the operand tables (B2_FULL)
export LANG=C.UTF-8 LC_ALL=C.UTF-8 B2_FULL=1; cd /home/user/nelisp
T=$PWD/test/$2.el
emacs --batch -Q -l $T > /tmp/w/f.gnu 2>/dev/null
NELISP_HOME=$PWD NELISP_GNU_LISP=$PWD/vendor/emacs-lisp /tmp/$1/nelisp --cold-load-from /tmp/$1/nemacs-runtime.dump --eval "(progn (nemacs-runtime-dump-reinit) (load \"$T\" nil t t t))" > /tmp/w/f.ne 2>/tmp/w/f.err
python3 - <<'P'
def split(l):
    # split top-level list elements of the value
    i=l.find(b' (') ; 
    out=[];d=0;cur=b'';ins=False;k=0
    s=l
    while k<len(s):
        c=s[k:k+1]
        if ins:
            cur+=c
            if c==b'\\': k+=1;cur+=s[k:k+1]
            elif c==b'"': ins=False
        elif c==b'"': ins=True;cur+=c
        elif c in b'([': d+=1;cur+=c
        elif c in b')]': d-=1;cur+=c
        elif c==b' ' and d<=1: out.append(cur);cur=b''
        else: cur+=c
        k+=1
    out.append(cur);return out
a=open('/tmp/w/f.gnu','rb').read().split(b'\n');b=open('/tmp/w/f.ne','rb').read().split(b'\n')
print(len(a),len(b));n=0
for x,y in zip(a,b):
    if x!=y:
        p,q=split(x),split(y);n+=1
        if len(p)==len(q):
            print(p[0].decode('utf8','replace')[:60],[ (i,u.decode('utf8','replace')[:120],v.decode('utf8','replace')[:120]) for i,(u,v) in enumerate(zip(p,q)) if u!=v][:4])
        else: print('LEN',x[:300],y[:300])
print('differing lines',n)
P

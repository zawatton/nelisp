import sys,re
# print named (defun NAME anywhere, balanced
S=open('/home/user/nelisp/scripts/nelisp-standalone-build.el').read()
import glob
files=['/home/user/nelisp/scripts/nelisp-standalone-build.el','/home/user/nelisp/lisp/nelisp-cc-fx-call-primitives.el']+glob.glob('/home/user/nelisp/lisp/nelisp-cc-*.el')+glob.glob('/home/user/nelisp/lisp/*.el')
def bal(s,i):
    d=0;j=i
    while True:
        c=s[j]
        if c==';':
            j=s.index('\n',j);continue
        if c=='"':
            j+=1
            while s[j]!='"': j+=2 if s[j]=='\\' else 1
        elif c=='?' and s[j-1] in ' (\n':
            j+= 2 if s[j+1]=='\\' else 1
        elif c=='(':d+=1
        elif c==')':
            d-=1
            if d==0:return s[i:j+1]
        j+=1
cache={}
for n in sys.argv[1:]:
    ok=0
    for f in dict.fromkeys(files):
        s=cache.setdefault(f,open(f).read())
        for m in re.finditer(r'\(defun '+re.escape(n)+r'[ \n]',s):
            print(f";; {f.split('/')[-1]}:{s.count(chr(10),0,m.start())+1}")
            b=bal(s,m.start());col=m.start()-s.rfind('\n',0,m.start())-1
            print('\n'.join(l[min(col,len(l)-len(l.lstrip())):] for l in b.split('\n')));ok=1
        if ok:break
    if not ok:print('?? ',n)

import sys,re,glob
fs=['scripts/nelisp-standalone-build.el','lisp/nelisp-cc-fx-call-primitives.el']+glob.glob('lisp/nelisp-cc*.el')+glob.glob('scripts/native/*.el')
T=[(f,open(f).read()) for f in dict.fromkeys(fs)]
def end(t,i):
    k=i;dep=0;ins=False
    while 1:
        c=t[k]
        if ins:
            if c=='\\':k+=1
            elif c=='"':ins=False
        elif c=='"':ins=True
        elif c==';': k=t.index('\n',k)
        elif c=='?' and t[k-1] in ' (': k+=2 if t[k+1]=='\\' else 1
        elif c=='(':dep+=1
        elif c==')':
            dep-=1
            if dep==0:return k+1
        k+=1
for n in sys.argv[1:]:
    for f,t in T:
        i=t.find('(defun '+n+' ')
        if i>=0: print(f,t.count('\n',0,i)+1); print(t[i:end(t,i)][:5500]);print(); break
    else: print('??',n)

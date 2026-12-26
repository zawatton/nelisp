import re,sys
# extract named defs nested in unless forms from a file and emit bare
f,*names=sys.argv[1:]
s=open(f).read()
def form(i):
    d=0;k=i;st=False
    while True:
        c=s[k]
        if st:
            if c=='\\': k+=1
            elif c=='"': st=False
        elif c=='"': st=True
        elif c==';':
            k=s.index('\n',k)
        elif c=='?' and s[k-1] in ' (\n\'':
            k+= 2 if s[k+1]=='\\' else 1
        elif c=='(' or c=='[': d+=1
        elif c==')' or c==']':
            d-=1
            if d==0: return s[i:k+1]
        k+=1
print(";; -*- lexical-binding: t -*-")
for n in names:
    m=re.search(r'\((?:defun|defmacro|defsubst) '+re.escape(n)+r'[ \n]',s); print(form(m.start())+"\n")

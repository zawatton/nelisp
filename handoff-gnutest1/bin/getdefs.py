import sys,re
f=sys.argv[1]; s=open('/home/user/nelisp/'+f).read(); out=[';; -*- lexical-binding: t -*-']
for n in sys.argv[2:]:
    ms=list(re.finditer(r'^ *\((?:defun|defmacro|defsubst|defvar) %s[ \n]'%re.escape(n),s,re.M))
    for m in ms[:1]:
        i=s.index('(',m.start()); d=0; k=i; instr=False
        while True:
            c=s[k]
            if instr:
                if c=='\\': k+=1
                elif c=='"': instr=False
            elif c=='"': instr=True
            elif c==';': k=s.index('\n',k)
            elif c=='?' and s[k-1] in ' (\n\'': 
                k+= 2 if s[k+1]=='\\' else 1
            elif c=='(' : d+=1
            elif c==')':
                d-=1
                if d==0: break
            k+=1
        out.append(s[i:k+1])
    if not ms: print('missing',n,file=sys.stderr)
print('\n\n'.join(out))

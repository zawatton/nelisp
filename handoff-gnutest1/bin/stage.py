#!/usr/bin/env python3
"stage.py FILE REGEX [n]: stage the hunks of FILE whose text matches REGEX (or list)"
import subprocess,sys,re
C='/home/user/nelisp'
f,rx=sys.argv[1:3]
R=lambda *a,**k: subprocess.run(a,capture_output=True,cwd=C,**k).stdout
d=R('git','diff','-U0',f).decode()
idx=R('git','show',':'+f).decode().split('\n')
_,*hs=re.split(r'(?m)^(?=@@ )',d)
pick=[h for h in hs if re.search(rx,h)]
for h in reversed(pick):
    m=re.match(r'@@ -(\d+)(?:,(\d+))? ',h); a=int(m[1]); n=1 if m[2] is None else int(m[2])
    body=h.split('\n')[1:]; old=[l[1:] for l in body if l[:1]=='-']; new=[l[1:] for l in body if l[:1]=='+']
    s=a if n==0 else a-1
    assert idx[s:s+n]==old,(h[:80])
    idx[s:s+n]=new
print(len(pick),'of',len(hs)); [print('  ',h.split('\n')[0][:90],'|',h.split('\n')[1][:70]) for h in hs if h not in pick]
b=subprocess.run(['git','hash-object','-w','--stdin'],input='\n'.join(idx).encode(),capture_output=True,cwd=C).stdout.decode().strip()
mode=R('git','ls-files','-s',f).decode().split()[0]
subprocess.run(['git','update-index','--cacheinfo',f'{mode},{b},{f}'],check=True,cwd=C)

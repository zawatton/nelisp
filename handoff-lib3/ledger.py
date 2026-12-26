"""Regenerate the accepted set and repin divergent collisions."""
import re,subprocess,os
old=open('scripts/nl-ns-accepted.el').read()
r=subprocess.run("NL_NS_GATE_WRITE=1 emacs -Q --batch -L packages/nl-prelude/src -L packages/nl-condition/src -L packages/nl-ns/src -l scripts/nl-ns-gate.el",shell=True,capture_output=True,text=True)
print(r.returncode,(r.stdout+r.stderr)[-600:])
new=open('scripts/nl-ns-accepted.el').read()
K=re.compile(r'"(ns-collision-divergent\t[^"]*)"')
o,n=set(K.findall(old)),set(K.findall(new))
key=lambda k:k.split('\t')[1:3]
b='tools/ns-inventory-baseline.txt'; s=open(b).read()
for k in sorted(n-o):
    pat=re.compile(r'^pinned-collision ns-collision-divergent\t'+re.escape(k.split('\t')[1])+r'\t[^\n]*$',re.M)
    line='pinned-collision '+k
    if pat.search(s): s=pat.sub(lambda m:line,s,count=1); print('repin',k)
    else: s=s.rstrip('\n')+'\n'+line+'\n'; print('NEW',k)
for k in sorted(o-n):
    if key(k) not in [key(x) for x in n]: print('GONE',k)
open(b,'w').write(s)

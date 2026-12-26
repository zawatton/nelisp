#!/usr/bin/env python3
"""check-word-address.py: find tagged words passed as addresses and vice versa.

Usage (from the tree root):  python3 tools/ai/check-word-address.py [REV]

Without REV the working tree is checked, otherwise the files at git REV.
For every native `nl_'/`m5_' defun a parameter is classed as a tagged word
(accessed at offset 2 mod 8, or through P-6, P-4 or a word accessor) or as an
address (offset 0 mod 8), and the classes are compared at each call.  A
MISMATCH line names caller, callee, argument index and argument.  It is a
heuristic: arguments without a visible class are not checked, and BOTH lines
(mixed use of one parameter) are only hints.  Exit status 1 on a mismatch.
"""
import re
import subprocess
import sys

TOK = re.compile(r';[^\n]*|"(?:\\.|[^"\\])*"|\?\\?.|[()]|[^\s()";]+', re.S)


def one(s, i):
    st = []
    for m in TOK.finditer(s, i):
        t = m.group()
        if t[0] == ';' or t in ("'", "`", ","):
            continue
        if t == '(':
            st.append([])
        elif t == ')':
            x = st.pop()
            if not st:
                return x
            st[-1].append(x)
        else:
            st[-1].append(t)


def scan(s, out):
    for m in re.finditer(r'^[ \t]*\(defun ((?:nl|m5)_[^ \n]+) ', s, re.M):
        t = one(s, s.index('(', m.start()))
        if t:
            out[m.group(1)] = t


new = {}
for f in ['lisp/nelisp-cc-fx-call-primitives.el', 'scripts/nelisp-standalone-build.el',
          'lisp/nelisp-cc-regexp-compile.el']:
    if len(sys.argv) > 1:
        scan(subprocess.run(['git', 'show', sys.argv[1] + ':' + f], capture_output=True,
                            text=True, check=True).stdout, new)
    else:
        scan(open(f).read(), new)

def walk(t):
    yield t
    if isinstance(t,list):
        for x in t: yield from walk(x)
kind={}
for n,d in new.items():
    for k,p in enumerate(d[2]):
        w=a=False
        for x in walk(d[3:]):
            if not isinstance(x,list) or len(x)<2: continue
            if x[0]=='-' and x[1]==p and len(x)==3 and x[2] in('4','6'): w=True
            if x[0] in('nl_val_tag','nl_bi_strptr','nl_gb_record','nl_vector_length','nl_vector_slot_word','nl_la_vector_p') and x[1]==p: w=True
            if str(x[0]).startswith(('ptr-read','ptr-write')) and len(x)>2:
                base,off=x[1],x[2]
                if base==p:
                    if isinstance(off,str) and off.isdigit():
                        if int(off)%8==2: w=True
                        else: a=True
                    elif isinstance(off,list) and off[:2]==['+','2']: w=True
                elif base==['-',p,'6']: w=True
        if n in('nl_vector_length','nl_vector_slot_word'): w,a=True,False
        if w and a: print('BOTH',n,p)
        if w or a: kind[(n,k)]='word' if w else 'addr'
changed={n for n in new if re.match(r"nl_(rx|la|rxc|rxbuf|rxsm)|m5_rx",n)}
bad=0
# propagate kinds through direct forwarding
for _ in range(5):
    for n,d in new.items():
        for x in walk(d[3:]):
            if isinstance(x,list) and x and isinstance(x[0],str) and x[0] in new:
                for k,arg in enumerate(x[1:]):
                    if isinstance(arg,str) and arg in d[2] and (x[0],k) in kind and (n,d[2].index(arg)) not in kind:
                        kind[(n,d[2].index(arg))]=kind[(x[0],k)]
def akind(n,d,arg,env):
    if isinstance(arg,str):
        if arg in d[2]: return kind.get((n,d[2].index(arg)))
        if arg in env: return env[arg]
        return None
    if arg[:1]==['-'] and len(arg)==3 and arg[2] in('4','6'): return 'addr'
    if arg[:1]==['+'] and len(arg)==3 and arg[2] in('4','6'): return 'word'
    if arg and arg[0] in('alloc-bytes','nl_os_alloc_chunk','nl_bi_strptr','data-addr'): return 'addr'
    if arg and arg[0] in('nl_la_value','nl_gb_record','nl_string_new','nl_rx_compile_copy','nl_arg_word'): return 'word'
    return None
cnt=0
for n in sorted(changed):
    d=new[n]; env={}
    for x in walk(d[3:]):
        if isinstance(x,list) and x and x[0]=='let*':
            for b in x[1]:
                if isinstance(b,list) and len(b)==2:
                    k=akind(n,d,b[1],env)
                    if k: env[b[0]]=k
    for x in walk(d[3:]):
        if isinstance(x,list) and x and isinstance(x[0],str) and x[0] in new:
            c=new[x[0]]
            if len(x)-1!=len(c[2]): print('ARITY',n,x[0],len(x)-1,len(c[2]))
            for k,arg in enumerate(x[1:]):
                want=kind.get((x[0],k)); got=akind(n,d,arg,env)
                if want and got:
                    cnt+=1
                    if want!=got: bad+=1; print('MISMATCH',n,'->',x[0],k,arg,'want',want,'got',got)
print('functions',len(changed),'arguments checked',cnt,'mismatches',bad)
sys.exit(1 if bad else 0)

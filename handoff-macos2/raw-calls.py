import re,subprocess,sys,collections
# interpreted / lisp-level raw numbers
pat=re.compile(r"\((syscall-direct|nelisp--syscall|nelisp--syscall-path|nelisp--syscall-path-int|nelisp--syscall-path2|nelisp--syscall-[a-z0-9-]+|nl-syscall[a-z-]*)[\s\n]+(#x[0-9a-fA-F]+|-?\d+|\()")
files=subprocess.run("git ls-files lisp packages scripts | grep '\.el$'",shell=True,capture_output=True,text=True).stdout.split()
c=collections.defaultdict(lambda: collections.Counter())
for f in files:
    s=open(f,errors='replace').read()
    for m in pat.finditer(s):
        c[f][(m[1],m[2])]+=1
for f in sorted(c): print(f, ' '.join(f"{a[0].replace('nelisp--syscall','~')}:{a[1]}x{n}" for a,n in sorted(c[f].items())))

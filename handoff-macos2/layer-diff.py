import sys,re
s=open(sys.argv[1]).read()
for m in re.finditer(r'\(ert-test-failed\s+\((\S+) :linux\s+"((?:[^"\\]|\\.)*)"\s+:macos\s+\((\S+)\s+\.\s+"((?:[^"\\]|\\.)*)"',s,re.S):
    a=m[2].replace('\\n','\n').split('\n'); b=m[4].replace('\\n','\n').split('\n')
    p=lambda l:{x.split(' ')[0]:x.split(' ')[1] for x in l if re.match(r'^\d+ -?\d+$',x)}
    d,e=p(a),p(b)
    print(m[1],'status',m[3],len(d),len(e),[y for y in b if y and not re.match(r'^\d+ -?\d+$',y)][:8])
    print('  ',[(k,d.get(k),e.get(k)) for k in sorted(set(d)|set(e),key=int) if d.get(k)!=e.get(k)][:40])
print('\n'.join(l[:90] for l in s.split('\n') if re.match(r'^ +(FAILED|SKIPPED) .*\(|^Ran',l)))

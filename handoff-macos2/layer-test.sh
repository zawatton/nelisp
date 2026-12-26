cd /home/user/nelisp
timeout 900 emacs --batch -Q -L lisp -L src -L scripts --eval '(setq backtrace-on-error-noninteractive nil ert-batch-backtrace-right-margin nil ert-batch-print-length nil ert-batch-print-level nil load-prefer-newer t)' -l test/nelisp-darwin-libsystem-test.el --eval "(progn (setq ert-batch-backtrace-line-length 80) (ert-run-tests-batch-and-exit \"$1\"))" > /tmp/t-$2.log 2>&1
python3 - $2 <<'P'
import sys,re
s=open('/tmp/t-%s.log'%sys.argv[1]).read()
for m in re.finditer(r'\(ert-test-failed\s+\((\S+) :linux\s+"(.*?)"\s+:macos\s+\((\S+) \.?\s*"(.*?)"\)',s,re.S):
    a=m[2].split('\n'); b=m[4].split('\n')
    print(m[1],'status',m[3],'lines',len(a),len(b))
    d=dict(x.split(' ',1) for x in a if ' ' in x)
    print('  other lines:',[y for y in b if not re.match(r'^\d+ -?\d+$',y)][:8])
    e=dict(x.split(' ',1) for x in b if re.match(r'^\d+ -?\d+$',x))
    print('  ',[(k,d.get(k),e.get(k)) for k in sorted(set(d)|set(e),key=int) if d.get(k)!=e.get(k)][:40])
print('\n'.join(l for l in s.split('\n') if re.match(r'^ +(FAILED|passed|SKIPPED) .*\(|^Ran',l)))
P

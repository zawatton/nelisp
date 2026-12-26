import re
s=open('/home/user/nelisp/packages/emacs-lib-core/src/emacs-cc-thread-1.el').read()
s=re.sub(r"\(unless \(fboundp '[a-z-]+\)\n","(progn\n",s)
open('/tmp/thr3.el','w').write(s)
s=re.sub(r"\(nelisp-thread-join ([^()]+|\([^()]*\)) ([^() ]+) ([^() ]+|\([^()]*\))\)",r"(progn (nelisp-thread-atomic-add \3 1) (nelisp-thread-join \1 \2))",s)
open('/tmp/thr.el','w').write(s)

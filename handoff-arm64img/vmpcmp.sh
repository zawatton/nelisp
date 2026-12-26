cd /home/user/nelisp; export LANG=C.UTF-8 LC_ALL=C.UTF-8
one(){ emacs -Q --batch -L lisp -L scripts --eval "(progn (load \"$1\" nil t t) (dolist (a '($3)) (let* ((u (nelisp-vmproto-unit a))) (princ (format \"%s %s %d\n\" a (md5 (prin1-to-string u) nil nil 'utf-8) (length (cdr (assq 'text (plist-get (if (keywordp (car u)) u (cdr u)) :sections)))))))))"; }
echo old; one /tmp/vmproto.bak.el x "sysv win64"; echo new; one $PWD/scripts/nelisp-vmproto.el x "sysv win64 linux-aarch64"

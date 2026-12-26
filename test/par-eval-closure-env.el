;;; -*- lexical-binding: t; -*-
(progn
 (defvar nv-s1 1)
 (let ((o (eval '(lambda () (lambda () 1)) '(nv-s1 nv-ns1 t))))
  (funcall o)
  (funcall o)
  (prin1 (aref o 2))))

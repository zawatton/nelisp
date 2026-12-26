;;; -*- lexical-binding: t -*-
(defvar t2-p 1) (defvar-local t2-l 1)
(defalias 'f1 (byte-compile (lambda (g) (let ((case-fold-search 5)) (funcall g)))))
(defalias 'f2 (byte-compile (lambda (g) (let ((t2-l 5)) (funcall g)))))
(defalias 'f3 (byte-compile (lambda (g) (let ((t2-p 5)) (funcall g)))))
(princ (list
 (with-temp-buffer (setq case-fold-search 7) (list (f1 (lambda () (list case-fold-search (default-value 'case-fold-search)))) case-fold-search (default-value 'case-fold-search)))
 (f1 (lambda () (setq-local case-fold-search 9) (prog1 (list case-fold-search (default-value 'case-fold-search)) (kill-local-variable 'case-fold-search)))) case-fold-search
 (f1 (lambda () (setq-local case-fold-search 9))) case-fold-search (default-value 'case-fold-search) (kill-local-variable 'case-fold-search) case-fold-search
 (f1 (lambda () (default-toplevel-value 'case-fold-search)))
 (f1 (lambda () (set-default-toplevel-value 'case-fold-search 8) case-fold-search)) case-fold-search (setq-default case-fold-search t)
 (f3 (lambda () (default-toplevel-value 't2-p)))
 (f3 (lambda () (set-default-toplevel-value 't2-p 8) t2-p)) t2-p
 (f2 (lambda () (default-toplevel-value 't2-l)))
 (f2 (lambda () (set-default-toplevel-value 't2-l 8) t2-l)) t2-l
 (f2 (lambda () (setq t2-l 6) (list t2-l (default-value 't2-l) (local-variable-p 't2-l)))) t2-l (local-variable-p 't2-l) (default-value 't2-l)
 (f2 (lambda () (with-temp-buffer (list t2-l (setq t2-l 9) (default-value 't2-l)))))
 (with-temp-buffer (setq t2-l 3) (list (f2 (lambda () (list t2-l (default-value 't2-l) (with-temp-buffer t2-l) (default-toplevel-value 't2-l)))) t2-l (f2 (lambda () (kill-local-variable 't2-l) t2-l)) t2-l (local-variable-p 't2-l)))
 (f2 (lambda () (f2 (lambda () (f3 (lambda () (list t2-l (default-toplevel-value 't2-l)))))))) t2-l
 (condition-case e (f2 (lambda () (makunbound 't2-l) t2-l)) (error e)) t2-l
 (condition-case e (f2 (lambda () (error "x"))) (error e)) t2-l
 (catch 'a (f2 (lambda () (throw 'a t2-l)))) t2-l
))

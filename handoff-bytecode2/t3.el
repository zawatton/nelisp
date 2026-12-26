;;; -*- lexical-binding: t -*-
(defvar-local t2-l 1) (defvar t2-p 1) (defvar out nil) (defvar go nil)
(defalias 'f2 (byte-compile (lambda (g) (let ((t2-l 5)) (funcall g)))))
(defalias 'f3 (byte-compile (lambda (g) (let ((t2-p 5)) (funcall g)))))
(defun th (f) (setq out nil) (let ((h (make-thread (lambda () (setq out (list t2-l t2-p (default-value 't2-l))))))) (while (thread-live-p h) (thread-yield)) (ignore h)) (list out t2-l t2-p (default-value 't2-l)))
(princ (list (f3 (lambda () (th 1))) t2-p (f2 (lambda () (th 1))) t2-l (with-temp-buffer (setq t2-l 3) (list (f2 (lambda () (th 1))) t2-l)) t2-l))

;;; -*- lexical-binding: t; -*-
(module-load "/tmp/mt/test/src/emacs-module-resources/mod-test.so")
(defun lisp-signal () (signal 'error 56))
(defun hb (f) (condition-case nil (handler-bind ((error (lambda (e) (let (l) (mapbacktrace (lambda (ev f a fl) (push (if (symbolp f) f 'L) l))) (prin1 (seq-take (nreverse l) 14)) (terpri))))) (funcall f)) (error nil)))
(hb (lambda () (lisp-signal)))
(hb (lambda () (car 1)))
(hb (lambda () (mod-test-signal)))
(hb (lambda () (mod-test-sum 1 "a")))

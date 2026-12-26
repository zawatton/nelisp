;;; par-cxman2-advertised-calling.el --- advertised calling convention calls -*- lexical-binding: t; -*-
(defun cxman2-advertised-target (x) x)
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'advertised-normal (set-advertised-calling-convention 'cxman2-advertised-target '(x) "31.1"))) (terpri)
(prin1 (list 'advertised-edge (set-advertised-calling-convention 'cxman2-advertised-target nil nil))) (terpri)
(prin1 (list 'advertised-wrong (cxman2-capture (lambda () (set-advertised-calling-convention 'cxman2-no-such-function '(x) "31.1"))))) (terpri)

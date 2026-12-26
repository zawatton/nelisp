;;; cxman2 compile-time macro calls -*- lexical-binding: t; -*-
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'eval-and-compile-normal (eval '(eval-and-compile (+ 1 2))))) (terpri)
(prin1 (list 'eval-and-compile-edge (eval '(eval-and-compile)))) (terpri)
(prin1 (list 'eval-and-compile-wrong (cxman2-capture (lambda () (eval '(eval-and-compile . 17)))))) (terpri)
(prin1 (list 'eval-when-compile-normal (eval '(eval-when-compile (+ 2 3))))) (terpri)
(prin1 (list 'eval-when-compile-edge (eval '(eval-when-compile)))) (terpri)
(prin1 (list 'eval-when-compile-wrong (cxman2-capture (lambda () (eval '(eval-when-compile . 17)))))) (terpri)

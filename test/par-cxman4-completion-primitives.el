;;; par-cxman4-completion-primitives.el --- Completion primitive parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((table '("alpha" "alpine" "beta")))
  (prin1
   (list (list (try-completion "al" table)
               (try-completion "z" table)
               (cxman4-capture-call #'try-completion 17 table))
         (list (all-completions "a" table)
               (all-completions "z" table)
               (cxman4-capture-call #'all-completions 17 table))
         (list (test-completion "alpha" table)
               (test-completion "alph" table)
               (cxman4-capture-call #'test-completion 17 table))))
  (terpri))

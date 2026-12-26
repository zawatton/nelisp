;;; par-cxman4-y-or-n-p.el --- y-or-n prompt parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((original (symbol-function 'read-string))
      (answers nil))
  (unwind-protect
      (progn
        (fset 'read-string (lambda (&rest _ignored) (pop answers)))
        (setq answers '("y"))
        (let ((yes (y-or-n-p "Proceed?")))
          (setq answers '("n"))
          (let ((no (y-or-n-p "")))
            (setq answers '("" "Y"))
            (prin1 (list yes no (y-or-n-p "Retry?")
                         (cxman4-capture-call #'y-or-n-p)
                         (cxman4-capture-call #'y-or-n-p "Question?" t)))
            (terpri))))
    (fset 'read-string original)))

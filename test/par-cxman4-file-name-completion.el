;;; par-cxman4-file-name-completion.el --- File completion parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((dir (make-temp-file "cxman4-complete-" t)))
  (unwind-protect
      (progn
        (write-region "" nil (expand-file-name "alpha" dir) nil 'silent)
        (dolist (value
                 (list
                  (file-name-completion "a" dir)
                  (file-name-completion "z" dir)
                  (cxman4-capture-call #'file-name-completion 42 dir)
                  (file-name-all-completions "a" dir)
                  (file-name-all-completions "z" dir)
                  (cxman4-capture-call #'file-name-all-completions 42 dir)))
          (prin1 value) (terpri)))
    (delete-directory dir t)))

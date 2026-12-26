;;; par-cxman4-file-expand-wildcards.el --- wildcard expansion parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((directory (make-temp-file "cxman4-glob-" t)))
  (unwind-protect
      (progn
        (with-temp-file (expand-file-name "alpha" directory))
        (with-temp-file (expand-file-name "alpine" directory))
        (prin1 (list
                (mapcar #'file-name-nondirectory
                        (file-expand-wildcards (expand-file-name "al*" directory)))
                (file-expand-wildcards (expand-file-name "missing*" directory))
                (cxman4-capture-call #'file-expand-wildcards 17)))
        (terpri))
    (delete-directory directory t)))

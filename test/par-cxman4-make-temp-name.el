;;; par-cxman4-make-temp-name.el --- temporary name parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((base (expand-file-name "cxman4-name-" temporary-file-directory)))
  (prin1 (list
          (let ((name (make-temp-name base)))
            (and (string-prefix-p base name) (not (file-exists-p name))))
          (let ((name (make-temp-name temporary-file-directory)))
            (and (stringp name) (string-prefix-p temporary-file-directory name)))
          (cxman4-capture-call #'make-temp-name 17)))
  (terpri))

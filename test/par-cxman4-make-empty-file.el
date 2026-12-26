;;; par-cxman4-make-empty-file.el --- empty file creation parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((directory (make-temp-file "cxman4-empty-" t)))
  (unwind-protect
      (let ((file (expand-file-name "plain" directory))
            (nested (expand-file-name "new/parents/empty" directory)))
        (prin1 (list
                (progn (make-empty-file file) (file-regular-p file))
                (progn (make-empty-file nested 'parents)
                       (and (file-regular-p nested)
                            (= (file-attribute-size (file-attributes nested)) 0)))
                (cxman4-capture-call #'make-empty-file 17)))
        (terpri))
    (delete-directory directory t)))

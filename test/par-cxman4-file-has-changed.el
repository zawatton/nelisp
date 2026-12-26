;;; par-cxman4-file-has-changed.el --- file change cache parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((file (make-temp-file "cxman4-change-"))
      (tag 'cxman4-file-change))
  (unwind-protect
      (progn
        (set-file-times file (seconds-to-time 100))
        (prin1 (list (and (file-has-changed-p file tag) t)
                     (file-has-changed-p file tag)
                     (progn (with-temp-file file (insert "changed size"))
                            (and (file-has-changed-p file tag) t))
                     (cxman4-capture-call #'file-has-changed-p file 17)))
        (terpri))
    (delete-file file)))

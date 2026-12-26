;;; par-cxman4-set-file-times.el --- file time setting parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((file (make-temp-file "cxman4-times-")))
  (unwind-protect
      (prin1 (list (set-file-times file (seconds-to-time 100))
                   (set-file-times file nil)
                   (cxman4-capture-call #'set-file-times file "bad")))
    (delete-file file)))
(terpri)

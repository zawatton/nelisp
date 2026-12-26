;;; par-cxman4-locate-dominating-file.el --- Dominating file lookup parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((directory (make-temp-file "cx4-locate-" t)))
  (unwind-protect
      (progn
        (with-temp-file (expand-file-name "marker" directory) (insert "x"))
        (prin1 (list (and (locate-dominating-file directory "marker") t)
                     (locate-dominating-file directory "missing")
                     (cxman4-capture-call #'locate-dominating-file 17 "marker"))))
    (delete-directory directory t)))
(terpri)

;;; par-cxman4-recent-autosave.el --- Recent auto save parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (with-temp-buffer
   (list (recent-auto-save-p)
         (progn (insert "changed") (set-buffer-auto-saved) (recent-auto-save-p))
         (cxman4-capture-call #'recent-auto-save-p t))))
(terpri)

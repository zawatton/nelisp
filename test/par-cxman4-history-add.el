;;; par-cxman4-history-add.el --- History addition parity -*- lexical-binding: t; -*-

(defvar cxman4-cxman4-history nil)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((cxman4-cxman4-history nil))
   (list (add-to-history 'cxman4-cxman4-history "alpha")
         (add-to-history 'cxman4-cxman4-history "")
         (add-to-history 'cxman4-cxman4-history "alpha")
         cxman4-cxman4-history
         (cxman4-capture-call #'add-to-history 'cxman4-cxman4-history 17))))
(terpri)

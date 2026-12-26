;;; par-cxman4-key-translate-remove.el --- Key translation removal parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((keyboard-translate-table (make-char-table 'keyboard-translate-table nil)))
  (key-translate "a" "b")
  (prin1 (list (progn (key-translate-remove "a")
                      (null (aref keyboard-translate-table ?a)))
               (key-translate-remove "z")
               (cxman4-capture-call #'key-translate-remove "ab"))))
(terpri)

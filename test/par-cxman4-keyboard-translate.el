;;; par-cxman4-keyboard-translate.el --- Keyboard translation parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((keyboard-translate-table (make-char-table 'keyboard-translate-table nil)))
  (prin1 (list (progn (keyboard-translate ?a ?b)
                      (= (aref keyboard-translate-table ?a) ?b))
               (progn (keyboard-translate ?a nil)
                      (null (aref keyboard-translate-table ?a)))
               (cxman4-capture-call #'keyboard-translate "a" ?b))))
(terpri)

;;; par-cxman4-substitute-key-definition.el --- Key substitution parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((map (make-sparse-keymap)))
  (define-key map "a" #'forward-char)
  (prin1 (list (progn (substitute-key-definition 'forward-char 'backward-char map)
                      (lookup-key map "a"))
               (substitute-key-definition 'ignore 'next-line map)
               (cxman4-capture-call #'substitute-key-definition 'ignore 'next-line 17))))
(terpri)

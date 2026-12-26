;;; par-cxman4-read-char-choice.el --- Character choice parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(defun cxman4-read-choice (event choices)
  (let ((unread-command-events (list event))
        (read-char-choice-use-read-key t)
        (original (symbol-function 'read-key)))
    (unwind-protect
        (progn
          (fset 'read-key (lambda (&rest _) (pop unread-command-events)))
          (read-char-choice "Pick" choices))
      (fset 'read-key original))))
(prin1 (cxman4-read-choice 97 '(97 98)))
(terpri)
(prin1 (cxman4-read-choice 955 '(955)))
(terpri)
(prin1 (cxman4-capture-call #'read-char-choice "Pick"))
(terpri)

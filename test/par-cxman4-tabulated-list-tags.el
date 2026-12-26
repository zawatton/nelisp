;;; par-cxman4-tabulated-list-tags.el --- Tabulated list tag parity -*- lexical-binding: t; -*-
(require 'tabulated-list)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(with-temp-buffer
  (setq tabulated-list-padding 1)
  (insert " entry\n")
  (put-text-property (point-min) (1- (point-max)) 'tabulated-list-entry ["entry"])
  (goto-char (point-min))
  (dolist (value
           (list
            (progn (tabulated-list-put-tag "D") (equal (char-to-string (char-after)) "D"))
            (progn (tabulated-list-put-tag "") (equal (char-to-string (char-after)) " "))
            (cxman4-capture-call #'tabulated-list-put-tag 42)
            (progn (tabulated-list-put-tag "D") (tabulated-list-clear-all-tags)
                   (equal (char-to-string (char-after)) " "))
            (tabulated-list-clear-all-tags)
            (cxman4-capture-call #'tabulated-list-clear-all-tags nil)))
    (prin1 value) (terpri)))

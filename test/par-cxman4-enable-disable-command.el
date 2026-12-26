;;; par-cxman4-enable-disable-command.el --- command toggle parity -*- lexical-binding: t; -*-
(require 'novice)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((original (symbol-function 'en/disable-command))
      (calls nil))
  (unwind-protect
      (progn
        (fset 'en/disable-command
              (lambda (command disable)
                (push (list command disable) calls)
                (list command disable)))
        (prin1
         (list
          (enable-command 'forward-char)
          (enable-command 'cxman4-not-a-command)
          (cxman4-capture-call #'enable-command)
          (cxman4-capture-call #'enable-command 'forward-char 'extra)
          (disable-command 'forward-char)
          (disable-command 'cxman4-not-a-command)
          (cxman4-capture-call #'disable-command)
          (cxman4-capture-call #'disable-command 'forward-char 'extra)
          (nreverse calls)))
        (terpri))
    (fset 'en/disable-command original)))

;;; par-cxman4-minibuffer-file-command-readers.el --- Directory and shell prompt parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(defun cxman4-with-function-result (name value thunk)
  (let ((original (symbol-function name)))
    (unwind-protect
        (progn (fset name (lambda (&rest _) value)) (funcall thunk))
      (fset name original))))
(prin1
 (list
  (list (cxman4-with-function-result
         'read-file-name "/tmp/" (lambda () (stringp (read-directory-name "Dir" "/tmp/"))))
        (cxman4-with-function-result
         'read-file-name "" (lambda () (equal (read-directory-name "Dir" "/tmp/") "")))
        (cxman4-capture-call #'read-directory-name "Dir" nil nil nil nil nil nil))
  (list (cxman4-with-function-result
         'read-from-minibuffer "echo ok" (lambda () (stringp (read-shell-command "Command"))))
        (cxman4-with-function-result
         'read-from-minibuffer " " (lambda () (stringp (read-shell-command "Command"))))
        (cxman4-capture-call #'read-shell-command "Command" nil nil nil nil nil))))
(terpri)

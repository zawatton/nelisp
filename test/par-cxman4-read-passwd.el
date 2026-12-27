;;; par-cxman4-read-passwd.el --- controlled password input parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((original (symbol-function 'read-string))
      (answers nil))
  (unwind-protect
      (progn
        (fset 'read-string (lambda (&rest _ignored)
                             (copy-sequence (pop answers))))
        (setq answers '("secret"))
        (let ((normal (read-passwd "Password: ")))
          (setq answers '("clear" "clear"))
          (let ((confirmed (read-passwd "" t "default")))
            (prin1 (list normal confirmed
                         (cxman4-capture-call #'read-passwd)
                         (cxman4-capture-call #'read-passwd "Password" nil nil nil)))
            (terpri))))
    (fset 'read-string original)))

;;; par-cxman4-directory-files-attributes.el --- directory metadata parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((directory (make-temp-file "cxman4-dfa-" t)))
  (unwind-protect
      (progn
        (with-temp-file (expand-file-name "alpha" directory))
        (with-temp-file (expand-file-name "beta" directory))
        (prin1 (list
                (mapcar #'car (directory-files-and-attributes directory nil "^[ab]"))
                (directory-files-and-attributes directory nil "^missing$")
                (cxman4-capture-call #'directory-files-and-attributes 17)))
        (terpri))
    (delete-directory directory t)))

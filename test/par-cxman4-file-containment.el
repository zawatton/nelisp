;;; par-cxman4-file-containment.el --- File path containment parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((root (make-temp-file "cxman4-contain-" t)))
   (unwind-protect
       (let ((child (expand-file-name "child" root)))
         (make-directory child)
         (with-temp-file (expand-file-name "file" child) (insert "x"))
         (list (list (abbreviate-file-name "/tmp")
                     (abbreviate-file-name "/")
                     (cxman4-capture-call #'abbreviate-file-name 17))
               (list (file-in-directory-p (expand-file-name "file" child) root)
                     (file-in-directory-p root child)
                     (cxman4-capture-call #'file-in-directory-p 17 root))))
     (delete-directory root t))))
(terpri)

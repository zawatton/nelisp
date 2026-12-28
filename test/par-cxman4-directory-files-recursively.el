;;; par-cxman4-directory-files-recursively.el --- Recursive listing parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((root (make-temp-file "cxman4-recursive-" t)))
   (unwind-protect
       (progn
         (make-directory (expand-file-name "nested" root))
         (with-temp-file (expand-file-name "a.txt" root) (insert "a"))
         (with-temp-file (expand-file-name "nested/b.txt" root) (insert "b"))
         (with-temp-file (expand-file-name "c.el" root) (insert "c"))
         (list (sort (mapcar #'file-name-nondirectory
                             (directory-files-recursively root "\.txt\'")) #'string<)
               (sort (mapcar #'file-name-nondirectory
                             (directory-files-recursively root "\.el\'")) #'string<)
               (cxman4-capture-call #'directory-files-recursively 17 "\.txt\'")))
     (delete-directory root t))))
(terpri)

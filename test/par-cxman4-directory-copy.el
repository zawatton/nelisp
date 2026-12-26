;;; par-cxman4-directory-copy.el --- Directory copy parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((root (make-temp-file "cxman4-dircopy-" t)))
   (unwind-protect
       (let ((source (expand-file-name "source" root))
             (dest (expand-file-name "dest" root))
             (empty (expand-file-name "empty" root)))
         (make-directory source)
         (make-directory empty)
         (with-temp-file (expand-file-name "member" source) (insert "x"))
         (list (list (copy-directory source dest nil t)
                     (file-exists-p (expand-file-name "member" dest))
                     (cxman4-capture-call #'copy-directory 17 dest))
               (list (directory-empty-p empty)
                     (directory-empty-p source)
                     (cxman4-capture-call #'directory-empty-p 17))))
     (delete-directory root t))))
(terpri)

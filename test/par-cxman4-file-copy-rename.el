;;; par-cxman4-file-copy-rename.el --- File copy and rename parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((root (make-temp-file "cxman4-copy-" t)))
   (unwind-protect
       (let ((source (expand-file-name "source" root))
             (copy (expand-file-name "copy" root))
             (renamed (expand-file-name "renamed" root)))
         (write-region "data" nil source nil 'silent)
         (list (list (copy-file source copy) (file-exists-p copy)
                     (copy-file source copy t)
                     (cxman4-capture-call #'copy-file source nil))
               (list (rename-file source renamed) (file-exists-p source)
                     (rename-file renamed copy t)
                     (cxman4-capture-call #'rename-file nil nil))))
     (delete-directory root t))))
(terpri)

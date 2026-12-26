;;; par-cxman4-file-completion.el --- File completion parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((directory (make-temp-file "cxman4-complete-" t)))
   (unwind-protect
       (progn
         (with-temp-file (expand-file-name "alpha" directory) (insert "a"))
         (with-temp-file (expand-file-name "beta.txt" directory) (insert "b"))
         (list
          (list (file-name-completion "al" directory)
                (file-name-completion "z" directory)
                (cxman4-capture-call #'file-name-completion 17 directory))
          (list (sort (file-name-all-completions "" directory) #'string<)
                (file-name-all-completions "beta" directory)
                (cxman4-capture-call #'file-name-all-completions 17 directory))
          (list (sort (directory-files directory nil "^[ab]" t) #'string<)
                (directory-files directory nil "^z" t)
                (cxman4-capture-call #'directory-files directory nil "^" nil t))))
     (delete-directory directory t))))
(terpri)

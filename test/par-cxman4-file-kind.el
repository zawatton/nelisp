;;; par-cxman4-file-kind.el --- File kind parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((directory (make-temp-file "cxman4-kind-" t)))
   (unwind-protect
       (let ((file (expand-file-name "plain" directory))
             (subdir (expand-file-name "subdir" directory)))
         (with-temp-file file (insert "x"))
         (make-directory subdir)
         (set-file-modes file #o644)
         (list (list (file-regular-p file) (file-regular-p subdir)
                     (cxman4-capture-call #'file-regular-p 17))
               (list (file-executable-p file)
                     (progn (set-file-modes file #o755) (file-executable-p file))
                     (cxman4-capture-call #'file-executable-p 17))))
     (delete-directory directory t))))
(terpri)

;;; par-cxman4-file-directory.el --- file type parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let* ((dir (make-temp-file "cxman4-file-kind-" t))
       (file (expand-file-name "out" dir))
       (missing (expand-file-name "absent" dir)))
  (unwind-protect
      (progn
        (write-region "ok" nil file)
        (prin1 (list (file-directory-p file)
                     (file-regular-p file)
                     (file-directory-p "")
                     (file-directory-p missing)
                     (cxman4-capture-call #'file-directory-p 17))))
    (delete-directory dir t)))
(terpri)

;;; par-cxman4-add-name-to-file.el --- hard link parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let* ((directory (make-temp-file "cxman4-link-" t))
       (source (expand-file-name "source" directory))
       (link (expand-file-name "linked" directory))
       (subdir (expand-file-name "nested" directory))
       (nested-link (concat subdir "/")))
  (unwind-protect
      (progn
        (with-temp-file source (insert "payload"))
        (make-directory subdir)
        (prin1 (list
                (progn (add-name-to-file source link)
                       (file-equal-p source link))
                (progn (add-name-to-file source nested-link)
                       (file-exists-p (expand-file-name "source" subdir)))
                (cxman4-capture-call #'add-name-to-file 17 link)))
        (terpri))
    (delete-directory directory t)))

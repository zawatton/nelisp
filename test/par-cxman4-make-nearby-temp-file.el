;;; par-cxman4-make-nearby-temp-file.el --- nearby temporary parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((directory (make-temp-file "cxman4-nearby-" t)))
  (unwind-protect
      (let ((default-directory (file-name-as-directory directory))
            (file nil) (empty nil))
        (unwind-protect
            (progn
              (setq file (make-nearby-temp-file "normal-" nil ".txt"))
              (setq empty (make-nearby-temp-file "" t))
              (prin1 (list (file-regular-p file)
                           (file-directory-p empty)
                           (cxman4-capture-call #'make-nearby-temp-file 17)))
              (terpri))
          (when (and file (file-exists-p file)) (delete-file file))
          (when (and empty (file-directory-p empty)) (delete-directory empty t))))
    (delete-directory directory t)))

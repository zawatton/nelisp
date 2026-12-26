;;; par-cxman4-lock-file-mode.el --- lock file mode parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(with-temp-buffer
  (let ((initial create-lockfiles))
    (unwind-protect
        (progn
          (lock-file-mode 1)
          (let ((enabled (list lock-file-mode create-lockfiles)))
            (lock-file-mode -1)
            (prin1 (list initial enabled (list lock-file-mode create-lockfiles)
                         (cxman4-capture-call #'lock-file-mode 1 2)))
            (terpri)))
      (setq create-lockfiles initial))))

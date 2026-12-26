;;; par-cxman4-file-locked-p.el --- file lock parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let* ((directory (make-temp-file "cxman4-lock-" t))
       (file (expand-file-name "locked" directory))
       (missing (expand-file-name "missing" directory))
       (buffer nil))
  (unwind-protect
      (progn
        (with-temp-file file (insert "lock"))
        (setq buffer (find-file-noselect file))
        (with-current-buffer buffer
          (goto-char (point-max))
          (insert "!")
          (lock-buffer)
          (prin1 (list (file-locked-p missing)
                       (eq t (file-locked-p file))
                       (cxman4-capture-call #'file-locked-p 17)))
          (terpri))
        (with-current-buffer buffer (unlock-buffer)))
    (when (buffer-live-p buffer) (kill-buffer buffer))
    (delete-directory directory t)))

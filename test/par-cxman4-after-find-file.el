;;; par-cxman4-after-find-file.el --- after-find-file parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((file (make-temp-file "cxman4-after-")))
  (unwind-protect
      (with-temp-buffer
        (setq buffer-file-name file)
        (prin1 (list (progn (after-find-file nil nil t nil t)
                            (list (buffer-live-p (current-buffer)) buffer-read-only))
                     (progn (after-find-file t nil t nil t)
                            (list (buffer-live-p (current-buffer)) buffer-read-only))
                     (cxman4-capture-call #'after-find-file nil nil nil nil nil nil)))
        (terpri))
    (delete-file file)))

;;; par-cxman4-create-file-buffer.el --- file buffer naming parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((first nil) (second nil))
  (unwind-protect
      (progn
        (setq first (create-file-buffer "cxman4-created.txt")
              second (create-file-buffer "cxman4-created.txt"))
        (prin1 (list (equal (buffer-name first) "cxman4-created.txt")
                     (and (string-prefix-p "cxman4-created.txt" (buffer-name second))
                          (not (equal (buffer-name first) (buffer-name second))))
                     (cxman4-capture-call #'create-file-buffer 17)))
        (terpri))
    (when (buffer-live-p first) (kill-buffer first))
    (when (buffer-live-p second) (kill-buffer second))))

;; -*- lexical-binding: t; -*-
(let ((target (get-buffer-create "*cxcmd1-prepend-target*")))
  (unwind-protect
      (progn
        (with-temp-buffer
          (insert "alpha beta")
          (prepend-to-buffer target (point-min) 6)
          (princ (format "source=%S " (buffer-string))))
        (with-current-buffer target
          (princ (format "target=%S" (buffer-string)))))
    (kill-buffer target)))

;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(let ((target "*cxcmd1-copy-target*"))
  (with-temp-buffer
    (insert "alpha beta")
    (goto-char (point-min))
    (set-mark 6)
    (setq mark-active t)
    (cl-letf (((symbol-function 'read-buffer)
               (lambda (&rest _args) target))
              ((symbol-function 'read-from-minibuffer)
               (lambda (&rest _args) target))
              ((symbol-function 'completing-read)
               (lambda (&rest _args) target)))
      (call-interactively 'copy-to-buffer)))
  (with-current-buffer target
    (princ (format "text=%S\n" (buffer-string))))
  (kill-buffer target))

;;; par-subr-var-aliases.el --- subr.el's aliases are preloaded  -*- lexical-binding: t; -*-
(princ (format "%S\n" (indirect-variable 'messages-buffer-max-lines)))
(princ (format "%S\n" (let ((message-log-max 7)) messages-buffer-max-lines)))
(defun par-said (form)
  (with-temp-buffer
    (call-process (expand-file-name invocation-name invocation-directory)
                  nil t nil "--batch" "-Q" "--eval" (prin1-to-string form))
    ;; A native-compiled GNU says so while loading.
    (prin1 (replace-regexp-in-string " (native-compiled elisp)" "" (buffer-string)))
    (terpri)))
(par-said '(load "subr"))

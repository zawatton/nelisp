;;; par-warn-batch.el --- warnings come from GNU's warnings.el  -*- lexical-binding: t; -*-
(defun par-said (form)
  (with-temp-buffer
    (call-process (expand-file-name invocation-name invocation-directory)
                  nil t nil "--batch" "-Q" "--eval" (prin1-to-string form))
    ;; GNU buffers stdout, where the bell goes, so count bells apart.
    (let ((text (buffer-string)))
      (princ (format "%S bells=%d\n" (replace-regexp-in-string "\a" "" text)
                     (1- (length (split-string text "\a"))))))))
(par-said '(warn "plain %s %d" "x" 3))
(par-said '(warn "with `quote'"))
(par-said '(lwarn 'foo :error "err %S" 'a))
(par-said '(display-warning '(a b) "multi\nline" :emergency))
(par-said '(display-warning 'x "debug" :debug))
(par-said '(progn (display-warning 'x "custom" :warning "*X*")
                  (princ (with-current-buffer "*X*" (buffer-string)))))
(par-said '(progn (require 'system-sleep)))
(par-said '(progn (ding) (ding t) (princ (list (ding) (beep)))))

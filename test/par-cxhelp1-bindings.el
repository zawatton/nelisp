;;; par-cxhelp1-bindings.el --- Bindings description parity -*- lexical-binding: t; -*-

(defun cxhelp1-bindings-command () (interactive))
(with-temp-buffer
  (use-local-map (make-sparse-keymap))
  (local-set-key (kbd "C-c z") 'cxhelp1-bindings-command)
  (describe-bindings)
  (with-current-buffer "*Help*"
    (let ((text (buffer-substring-no-properties (point-min) (point-max))))
      (princ (format "POINT=%d\nTEXT=%s\n"
                     (point) (base64-encode-string (encode-coding-string text 'utf-8-unix t) t))))))

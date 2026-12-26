;;; par-cxhelp1-keymap.el --- Keymap description parity -*- lexical-binding: t; -*-

(defvar cxhelp1-parity-map (make-sparse-keymap))
(defun cxhelp1-parity-command () (interactive))
(define-key cxhelp1-parity-map (kbd "C-c z") 'cxhelp1-parity-command)
(describe-keymap 'cxhelp1-parity-map)
(with-current-buffer "*Help*"
  (princ (format "%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max)) (point))))

;;; par-cxhelp1-bindings.el --- Bindings description parity -*- lexical-binding: t; -*-

(load-file (expand-file-name "cxhelp1-help-snapshot.el" (file-name-directory load-file-name)))

(defun cxhelp1-bindings-command () (interactive))
(with-temp-buffer
  (use-local-map (make-sparse-keymap))
  (local-set-key (kbd "C-c z") 'cxhelp1-bindings-command)
  (describe-bindings)
  (cxhelp1-help--print-snapshot "*Help*"))

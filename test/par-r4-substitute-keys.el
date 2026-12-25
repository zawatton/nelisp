;;; par-r4-substitute-keys.el --- Documentation key properties -*- lexical-binding: t; -*-

(defvar par-r4-keys-map (make-sparse-keymap))
(define-key par-r4-keys-map (kbd "C-c x") 'par-r4-key-command)

(let ((print-text-properties t)
      (text "\\<par-r4-keys-map>\\[par-r4-key-command] / \\[par-r4-key-unbound]"))
  (dolist (no-face '(nil t))
    (prin1 (list 'substitute no-face (format "%S" (substitute-command-keys text no-face))))
    (terpri)))

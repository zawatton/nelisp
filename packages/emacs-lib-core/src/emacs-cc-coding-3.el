;;; emacs-cc-coding-3.el --- Coding C-core replacements -*- lexical-binding: t; -*-

;;;; --- line ends -------------------------------------------------------

(defun emacs-cc-coding-3--eol-encode (text eol)
  "Convert LF in TEXT according to EOL when encoding."
  (cond ((eq eol 'dos) (replace-regexp-in-string "\n" "\r\n" text t t))
        ((eq eol 'mac) (replace-regexp-in-string "\n" "\r" text t t))
        (t text)))

(provide 'emacs-cc-coding-3)
;;; emacs-cc-coding-3.el ends here

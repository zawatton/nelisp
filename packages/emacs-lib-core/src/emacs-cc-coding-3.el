;;; emacs-cc-coding-3.el --- Coding C-core replacements -*- lexical-binding: t; -*-

;;;; --- line ends -------------------------------------------------------

(defun emacs-cc-coding-3--eol-decode (text eol)
  "Convert end-of-line sequences of TEXT according to EOL when decoding."
  (cond
   ((eq eol 'dos) (replace-regexp-in-string "\r\n" "\n" text t t))
   ((eq eol 'mac) (replace-regexp-in-string "\r" "\n" text t t))
   ((and (null eol) (string-match-p "\r\n" text)
         (not (string-match-p "[^\r]\n\\|\\`\n" text)))
    (replace-regexp-in-string "\r\n" "\n" text t t))
   (t text)))

(defun emacs-cc-coding-3--eol-encode (text eol)
  "Convert LF in TEXT according to EOL when encoding."
  (cond ((eq eol 'dos) (replace-regexp-in-string "\n" "\r\n" text t t))
        ((eq eol 'mac) (replace-regexp-in-string "\n" "\r" text t t))
        (t text)))

(provide 'emacs-cc-coding-3)
;;; emacs-cc-coding-3.el ends here

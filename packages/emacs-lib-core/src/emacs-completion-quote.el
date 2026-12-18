;;; emacs-completion-quote.el --- Filename quoting -*- lexical-binding: t; -*-

(defconst emacs-completion-quote--rris (symbol-function 'replace-regexp-in-string))
(defconst emacs-completion-quote--match (symbol-function 'string-match))
(defconst emacs-completion-quote--match-p (symbol-function 'string-match-p))
(defconst emacs-completion-quote--copy (symbol-function 'copy-sequence))

(defun emacs-completion-quote--double-dollars (string)
  "Quote dollar matches in STRING, preserving text properties and match data.
The reference is GNU minibuffer.el's `minibuffer--double-dollars'."
  (if (or (not (eq (symbol-function 'replace-regexp-in-string) emacs-completion-quote--rris))
          (not (eq (symbol-function 'string-match) emacs-completion-quote--match))
          (not (eq (symbol-function 'string-match-p) emacs-completion-quote--match-p))
          (not (eq (symbol-function 'copy-sequence) emacs-completion-quote--copy))
          (string-match-p "\\$" string))
      (replace-regexp-in-string "\\$" (lambda (dollar) (concat dollar dollar)) string)
    (copy-sequence string)))

(when (fboundp 'nelisp--eval-source-string)
  (defalias 'minibuffer--double-dollars #'emacs-completion-quote--double-dollars))

(provide 'emacs-completion-quote)

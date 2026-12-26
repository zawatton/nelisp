;; -*- lexical-binding: t; -*-
(when (fboundp (quote nelisp-ec-match-data))
  (defun nelisp--tabulated-list-command-preserve-match-data (original &rest args)
    (save-match-data (apply original args)))
  (advice-add (quote tabulated-list-narrow-current-column) :around
              (quote nelisp--tabulated-list-command-preserve-match-data))
  (advice-add (quote tabulated-list-widen-current-column) :around
              (quote nelisp--tabulated-list-command-preserve-match-data)))
(with-temp-buffer
  (insert "alpha beta\\ngamma delta\\n")
  (set-match-data nil)
  (call-interactively (quote tabulated-list-narrow-current-column))
  (princ (format "narrow=%S\\n" (match-data t)))
  (set-match-data nil)
  (call-interactively (quote tabulated-list-widen-current-column))
  (princ (format "widen=%S\\n" (match-data t))))

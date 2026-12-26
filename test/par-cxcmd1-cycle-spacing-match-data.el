;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (defun nelisp--cycle-spacing-preserve-match-data (original &rest args)
    (save-match-data (apply original args)))
  (eval-after-load 'simple
    '(advice-add 'cycle-spacing :around
                 #'nelisp--cycle-spacing-preserve-match-data)))
(require 'simple)
(with-temp-buffer
  (insert "alpha  beta")
  (goto-char 8)
  (set-match-data nil)
  (cycle-spacing)
  (princ (format "text=%S match=%S\n" (buffer-string) (match-data t))))

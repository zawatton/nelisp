;; -*- lexical-binding: t; -*-
(require (quote org-agenda))
(when (fboundp (quote nelisp-ec-match-data))
  (defun nelisp--org-agenda-to-appt-preserve-match-data (original &rest args)
    (save-match-data (apply original args)))
  (advice-add (quote org-agenda-to-appt) :around
              (quote nelisp--org-agenda-to-appt-preserve-match-data)))
(set-match-data nil)
(call-interactively (quote org-agenda-to-appt))
(princ (format "match=%S\\n" (match-data t)))

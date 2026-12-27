(defun nelisp--require-preserve-match-data (original &rest args)
  (save-match-data (apply original args)))
(unless (advice-member-p #'nelisp--require-preserve-match-data 'require)
  (advice-add 'require :around #'nelisp--require-preserve-match-data))

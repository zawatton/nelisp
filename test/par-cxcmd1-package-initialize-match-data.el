;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (defun nelisp--package-initialize-preserve-match-data (original &rest args)
    (save-match-data (apply original args)))
  (eval-after-load 'package
    '(advice-add 'package-initialize :around
                 #'nelisp--package-initialize-preserve-match-data)))
(require 'package)
(setq package-directory-list nil
      package-user-dir "/tmp/cxcmd-empty-packages"
      package-archives nil)
(set-match-data nil)
(call-interactively 'package-initialize)
(princ (format "package-initialize-match=%S\n" (match-data t)))

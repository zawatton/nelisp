;; -*- lexical-binding: t; -*-
(defun cxcmd1-read-color-around (original &rest args)
  (apply original args))
(eval-after-load 'nadvice
  (lambda () (advice-add 'read-color :around #'cxcmd1-read-color-around)))
(princ (format "advised=%S\n"
               (and (advice-member-p #'cxcmd1-read-color-around 'read-color) t)))

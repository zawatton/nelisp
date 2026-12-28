;; -*- lexical-binding: t; -*-
(require (quote cl-lib))
(require (quote keymap))
(when (fboundp (quote nelisp-ec-match-data))
  (defun nelisp--key-translate-select-init-table (original &rest args)
    (unless (char-table-p keyboard-translate-table)
      (setq keyboard-translate-table
            (make-char-table (quote keyboard-translate-table) nil)))
    (apply original args))
  (advice-add (quote key-translate-select) :around
              (quote nelisp--key-translate-select-init-table)))
(let ((completing-read-answer "a"))
  (cl-letf (((symbol-function (quote completing-read))
             (lambda (&rest _) completing-read-answer)))
    (call-interactively (quote key-translate-remove))))
(princ (format "table=%S a=%S\\n" (char-table-p keyboard-translate-table)
               (aref keyboard-translate-table ?a)))

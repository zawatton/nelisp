;;; ir-stx-row.el --- Byte-compiled char-syntax over Emacs Lisp source  -*- lexical-binding: t; -*-
(load (expand-file-name "syntax-entry-fixtures.el" (file-name-directory load-file-name)) nil t t)

(defun selfgate-stx (n)
  (selfgate-syntax-entry-elisp)
  (selfgate-syntax-entry-run
   n '(with-current-buffer selfgate-syntax-entry-buffer
        (progn (char-syntax (char-after (1+ (% (* i 7919) 300000)))) 0))))

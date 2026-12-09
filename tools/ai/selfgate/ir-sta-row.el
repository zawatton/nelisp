;;; ir-sta-row.el --- Byte-compiled syntax-after over Emacs Lisp source  -*- lexical-binding: t; -*-
(load (expand-file-name "syntax-entry-fixtures.el" (file-name-directory load-file-name)) nil t t)

(defun selfgate-sta (n)
  (selfgate-syntax-entry-elisp)
  (selfgate-syntax-entry-run
   n '(with-current-buffer selfgate-syntax-entry-buffer
        (syntax-after (1+ (% (* i 7919) 300000))))))

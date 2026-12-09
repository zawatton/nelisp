;;; ir-pind-row.el --- Indent a 80-line synthetic Python buffer  -*- lexical-binding: t; -*-
(load (expand-file-name "syntax-entry-fixtures.el" (file-name-directory load-file-name)) nil t t)

(defun selfgate-pind (n)
  (require 'python)
  (setq selfgate-syntax-entry-text (selfgate-syntax-entry-python))
  (selfgate-syntax-entry-run
   n '(with-temp-buffer
        (python-mode)
        (insert selfgate-syntax-entry-text)
        (indent-region (point-min) (point-max)) 0)))

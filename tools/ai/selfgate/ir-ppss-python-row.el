;;; ir-ppss-python-row.el --- Cold Python syntax state -*- lexical-binding: t; -*-
(load (expand-file-name "syntax-entry-fixtures.el" (file-name-directory load-file-name)) nil t t)

(defun selfgate-ppss-python (n)
  (require 'python)
  (setq selfgate-syntax-entry-text (selfgate-syntax-entry-python-classes))
  (with-temp-buffer
    (python-mode)
    (insert selfgate-syntax-entry-text)
    (garbage-collect)
    (selfgate-syntax-entry-run
     n '(progn (syntax-ppss (point-max)) 0))))

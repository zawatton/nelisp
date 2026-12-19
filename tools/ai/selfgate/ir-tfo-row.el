;;; ir-tfo-row.el --- Type in a fontified .org buffer -*- lexical-binding: t; -*-

(load (expand-file-name "gui-font-lock-rows.el" (file-name-directory load-file-name))
      nil t t)

(defun selfgate-tfo (n)
  "Measure N type steps in a fontified .org buffer."
  (selfgate-gfl-run 'org 'type n))

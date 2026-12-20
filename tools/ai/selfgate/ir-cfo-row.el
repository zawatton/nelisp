;;; ir-cfo-row.el --- Cursor in a fontified .org buffer -*- lexical-binding: t; -*-

(load (expand-file-name "gui-font-lock-rows.el" (file-name-directory load-file-name))
      nil t t)

(defun selfgate-cfo (n)
  "Measure N cursor steps in a fontified .org buffer."
  (selfgate-gfl-run 'org 'cursor n))

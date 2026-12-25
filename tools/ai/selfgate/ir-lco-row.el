;;; ir-lco-row.el --- Cursor keys in a large fontified .org buffer -*- lexical-binding: t; -*-

(load (expand-file-name "gui-font-lock-rows.el" (file-name-directory load-file-name))
      nil t t)

(defun selfgate-lco (n)
  "Measure N cursor keys in a large fontified .org buffer."
  (selfgate-gfl-run 'org 'cursor n 4000))

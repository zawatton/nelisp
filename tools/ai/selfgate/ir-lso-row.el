;;; ir-lso-row.el --- Scroll steps in a large fontified .org buffer -*- lexical-binding: t; -*-

(load (expand-file-name "gui-font-lock-rows.el" (file-name-directory load-file-name))
      nil t t)

(defun selfgate-lso (n)
  "Measure N scroll steps in a large fontified .org buffer."
  (selfgate-gfl-run 'org 'scroll n 4000))

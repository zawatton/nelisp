;;; ir-sfo-row.el --- Scroll in a fontified .org buffer -*- lexical-binding: t; -*-

(load (expand-file-name "gui-font-lock-rows.el" (file-name-directory load-file-name))
      nil t t)

(defun selfgate-sfo (n)
  "Measure N scroll steps in a fontified .org buffer."
  (selfgate-gfl-run 'org 'scroll n))

;;; ir-lst-row.el --- Scroll steps in a large plain-text buffer -*- lexical-binding: t; -*-

(load (expand-file-name "gui-font-lock-rows.el" (file-name-directory load-file-name))
      nil t t)

(defun selfgate-lst (n)
  "Measure N scroll steps in a large plain-text buffer."
  (selfgate-gfl-run 'text 'scroll n 4000))

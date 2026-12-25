;;; ir-sfe-row.el --- Scroll in a fontified .el buffer -*- lexical-binding: t; -*-

(load (expand-file-name "gui-font-lock-rows.el" (file-name-directory load-file-name))
      nil t t)

(defun selfgate-sfe (n)
  "Measure N scroll steps in a fontified .el buffer."
  (selfgate-gfl-run 'el 'scroll n))

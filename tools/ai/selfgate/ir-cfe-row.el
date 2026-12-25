;;; ir-cfe-row.el --- Cursor in a fontified .el buffer -*- lexical-binding: t; -*-

(load (expand-file-name "gui-font-lock-rows.el" (file-name-directory load-file-name))
      nil t t)

(defun selfgate-cfe (n)
  "Measure N cursor steps in a fontified .el buffer."
  (selfgate-gfl-run 'el 'cursor n))

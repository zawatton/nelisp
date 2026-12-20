;;; ir-tfe-row.el --- Type in a fontified .el buffer -*- lexical-binding: t; -*-

(load (expand-file-name "gui-font-lock-rows.el" (file-name-directory load-file-name))
      nil t t)

(defun selfgate-tfe (n)
  "Measure N type steps in a fontified .el buffer."
  (selfgate-gfl-run 'el 'type n))

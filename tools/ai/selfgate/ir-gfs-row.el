;;; ir-gfs-row.el --- Scrolling a large folded .org buffer -*- lexical-binding: t; -*-

(load (expand-file-name "gui-font-lock-rows.el" (file-name-directory load-file-name))
      nil t t)

(defun selfgate-gfs (n)
  "Measure N scrolls by three lines in a large folded .org buffer."
  (selfgate-gfl-run 'org 'scroll n 4000 t))

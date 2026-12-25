;;; ir-gft-row.el --- Typed keys in a large folded .org buffer -*- lexical-binding: t; -*-

(load (expand-file-name "gui-font-lock-rows.el" (file-name-directory load-file-name))
      nil t t)

(defun selfgate-gft (n)
  "Measure N typed keys in a large folded .org buffer."
  (selfgate-gfl-run 'org 'type n 4000 t))

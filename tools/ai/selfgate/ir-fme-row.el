;;; ir-fme-row.el --- Motion at the end of folded Org text with a scroll margin -*- lexical-binding: t; -*-

(load (expand-file-name "gui-font-lock-rows.el" (file-name-directory load-file-name))
      nil t t)

(defun selfgate-fme (n)
  "Measure N moves at the end of a folded .org buffer with a scroll margin."
  (selfgate-gfl-run 'org 'margin n 100 t))

;;; ir-rxoh-row.el --- Synthetic Org heading miss -*- lexical-binding: t; -*-
(load (expand-file-name "ir-rxos-row.el" (file-name-directory load-file-name)) nil t t)
(defun selfgate-rxoh (n)
  (selfgate-rxos-run n "^\\*+ ")
  (princ "IR-ROW-COMPLETE\n"))

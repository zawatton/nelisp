;;; type1-direct-edit-row.el --- Shared direct editing probe -*- lexical-binding: t; -*-

(setq-default lexical-binding t)
(let ((dir (file-name-directory load-file-name)))
  (load (expand-file-name "type1-probe.el" dir) nil t t)
  (load (expand-file-name "type1-census-driver.el" dir) nil t t))
(dolist (name '(type1-loop type1-direct type1-census-self-insert
                 type1-census-newline type1-census-delete))
  (fset name (byte-compile (symbol-function name))))

(defun selfgate-type1-direct-edit (n mode command)
  (type1-sample mode (type1-census-entry 'direct command) command n t)
  (princ "IR-ROW-COMPLETE\n"))

(provide 'type1-direct-edit-row)

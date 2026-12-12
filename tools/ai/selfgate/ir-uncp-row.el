;;; ir-uncp-row.el --- Uncomment python lines -*- lexical-binding: t; -*-

(defun selfgate-uncp (n)
  "Uncomment N lines and check the complete result."
  (with-temp-buffer
    (python-mode)
    (insert (apply #'concat (make-list n "# x = 42\n")))
    (goto-char (point-min))
    (pcf-ir-request 0)
    (uncomment-region (point-min) (point-max))
    (pcf-ir-request 1)
    (unless (equal (buffer-string) (apply #'concat (make-list n "x = 42\n")))
      (error "Wrong python uncomment result"))
    (princ "IR-ROW-COMPLETE\n")))

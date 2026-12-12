;;; ir-unc-row.el --- Uncomment emacs-lisp lines -*- lexical-binding: t; -*-

(defun selfgate-unc (n)
  "Uncomment N lines and check the complete result."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert (apply #'concat (make-list n ";; (setq x 42)\n")))
    (goto-char (point-min))
    (pcf-ir-request 0)
    (uncomment-region (point-min) (point-max))
    (pcf-ir-request 1)
    (unless (equal (buffer-string) (apply #'concat (make-list n "(setq x 42)\n")))
      (error "Wrong emacs-lisp uncomment result"))
    (princ "IR-ROW-COMPLETE\n")))

;;; par-process-environment-dynamic.el --- process env uses dynamic binding -*- lexical-binding: t; -*-

(let ((process-environment '("NELISP_CXCI1_ENV=seen"))
      (output (generate-new-buffer " *par-process-environment-dynamic*")))
  (unwind-protect
      (progn
        (process-file "/usr/bin/env" nil output nil)
        (with-current-buffer output
          (goto-char (point-min))
          (princ (if (re-search-forward "^NELISP_CXCI1_ENV=seen$" nil t)
                     "present" "missing"))
          (terpri)))
    (kill-buffer output)))

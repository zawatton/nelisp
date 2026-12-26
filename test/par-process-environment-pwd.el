;;; par-process-environment-pwd.el --- process-file repairs child PWD -*- lexical-binding: t; -*-

(let* ((directory (make-temp-file "par-process-pwd-" t))
       (process-environment '("PWD=/stale"))
       (default-directory directory)
       (output (generate-new-buffer " *par-process-environment-pwd*")))
  (unwind-protect
      (progn
        (process-file "/usr/bin/env" nil output nil)
        (with-current-buffer output
          (goto-char (point-min))
          (princ (if (re-search-forward
                      (concat "^PWD=" (regexp-quote (directory-file-name directory)) "$" ) nil t)
                     "corrected" "stale"))
          (terpri)))
    (kill-buffer output)
    (delete-directory directory t)))

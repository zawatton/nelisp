;;; -*- lexical-binding: t; -*-
(let* ((directory (make-temp-file "par-r105-org-" t))
       (file (expand-file-name "gen.org" directory))
       buffer)
  (unwind-protect
      (progn
        (write-region "" nil file nil 'silent)
        (setq buffer (find-file-noselect file))
        (with-current-buffer buffer
          (require 'ox-html)
          (let ((org-export-time-stamp-file nil)
                (org-html-validation-link nil)
                (user-full-name "Sample Author")
                (user-mail-address (and user-mail-address "sample@example.invalid"))
                (print-escape-newlines t))
            (prin1 (list (org-export-as 'html)))
            (terpri))))
    (when buffer (kill-buffer buffer))
    (delete-directory directory t)))

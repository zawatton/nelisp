;;; -*- lexical-binding: t; -*-
(require 'ox-html)

(defun par-r5-org-result (thunk)
  (prin1 (condition-case err (list 'ok (funcall thunk))
           (error err)))
  (terpri))

(with-temp-buffer
  (org-mode)
  (insert "#+TITLE: Public fixture\n\n* Heading\nAn example.\n")
  (let ((org-html-validation-link nil)
        (org-export-time-stamp-file nil)
        (user-full-name "Sample Author"))
    (dolist (address '(nil "sample@example.invalid"))
      (let ((user-mail-address address))
        (par-r5-org-result
         (lambda () (and (string-match-p "<html" (org-export-as 'html)) t)))))
    (par-r5-org-result
     (lambda () (and (string-match-p "<p>" (org-export-as 'html nil nil t)) t)))
    (let ((file (make-temp-file "par-r5-org-" nil ".html"))
          (user-mail-address "sample@example.invalid"))
      (unwind-protect
          (par-r5-org-result
           (lambda ()
             (org-export-to-file 'html file)
             (with-temp-buffer
               (insert-file-contents file)
               (and (search-forward "An example." nil t) t))))
        (delete-file file)))))

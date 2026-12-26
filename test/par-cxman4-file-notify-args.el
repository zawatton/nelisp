;;; par-cxman4-file-notify-args.el --- watch argument parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(require 'filenotify)
(let ((dir (make-temp-file "cxman4-watch-" t)))
  (unwind-protect
      (prin1 (list (cxman4-capture-call #'file-notify-add-watch dir nil #'ignore)
                   (cxman4-capture-call #'file-notify-add-watch dir '(invalid) #'ignore)
                   (cxman4-capture-call #'file-notify-add-watch dir '(change) nil)
                   (cxman4-capture-call #'file-notify-add-watch nil '(change) #'ignore)
                   (cxman4-capture-call #'file-notify-add-watch dir '(change))))
    (delete-directory dir t)))
(terpri)

;;; par-cxman4-find-file-noselect.el --- Visiting buffer parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((file (make-temp-file "cxman4-visit-"))
       buffer)
   (unwind-protect
       (progn
         (with-temp-file file (insert "visited"))
         (setq buffer (find-file-noselect file))
         (list (and (stringp (buffer-file-name buffer)) t)
               (eq buffer (find-file-noselect file))
               (cxman4-capture-call #'find-file-noselect 17)))
     (when (buffer-live-p buffer) (kill-buffer buffer))
     (delete-file file))))
(terpri)

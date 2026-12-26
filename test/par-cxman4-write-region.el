;;; par-cxman4-write-region.el --- write-region parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err
      (apply function arguments)
    (error
     (let ((data (cdr err)))
       (when (and (consp data) (stringp (car (last data))))
         (setcar (last data) (file-name-nondirectory (car (last data)))))
       (cons :error (cons (car err) data))))))
(let* ((dir (make-temp-file "cxman4-write-region-" t))
       (file (expand-file-name "out" dir))
       (missing (expand-file-name "absent/out" dir)))
  (unwind-protect
      (prin1 (list (write-region "ok" nil file)
                   (file-directory-p file)
                   (file-regular-p file)
                   (write-region "" nil file t)
                   (cxman4-capture-call #'write-region "x" nil missing)
                   (cxman4-capture-call #'write-region "x" nil 17)))
    (delete-directory dir t)))
(terpri)

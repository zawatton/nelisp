;;; par-cxman4-access-file.el --- File access parity -*- lexical-binding: t; -*-

(defun cxman4-capture-access (file mode)
  (condition-case err
      (access-file file mode)
    (error (car err))))
(prin1
 (let ((file (make-temp-file "cxman4-access-")))
   (unwind-protect
       (list (access-file file "r")
             (cxman4-capture-access (concat file "-missing") "r")
             (cxman4-capture-access 17 "r"))
     (delete-file file))))
(terpri)

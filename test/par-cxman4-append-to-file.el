;;; par-cxman4-append-to-file.el --- Append file parity -*- lexical-binding: t; -*-

(defun cxman4-capture-append (start end file)
  (condition-case err (append-to-file start end file)
    (error (car err))))
(prin1
 (let ((file (make-temp-file "cxman4-append-")))
   (unwind-protect
       (progn
         (append-to-file "alpha" nil file)
         (let ((after-write (with-temp-buffer
                              (insert-file-contents file)
                              (buffer-string))))
           (append-to-file "" nil file)
           (list after-write
                 (with-temp-buffer (insert-file-contents file) (buffer-string))
                 (cxman4-capture-append nil nil nil))))
     (delete-file file))))
(terpri)

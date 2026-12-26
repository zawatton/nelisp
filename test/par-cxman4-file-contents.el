;;; par-cxman4-file-contents.el --- File content parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err
      (apply function arguments)
    (error (list (car err) (cdr err)))))
(defun cxman4-read-file (function contents)
  (let ((file (make-temp-file "cxman4-read-")))
    (unwind-protect
        (progn
          (write-region contents nil file nil 'silent)
          (with-temp-buffer
            (let ((result (funcall function file)))
              (list (buffer-string) (cdr result)))))
      (delete-file file))))
(defun cxman4-write-size (contents)
  (let ((file (make-temp-file "cxman4-write-")))
    (unwind-protect
        (progn (write-region contents nil file nil 'silent)
               (file-attribute-size (file-attributes file)))
      (delete-file file))))
(prin1
 (list
  (list (cxman4-read-file #'insert-file-contents "alpha
")
        (cxman4-read-file #'insert-file-contents "")
        (cxman4-capture-call #'insert-file-contents nil))
  (list (cxman4-read-file #'insert-file-contents-literally "é
")
        (cxman4-read-file #'insert-file-contents-literally "")
        (cxman4-capture-call #'insert-file-contents-literally nil))
  (list (cxman4-write-size "alpha
")
        (cxman4-write-size "")
        (cxman4-capture-call #'write-region nil nil nil))))
(terpri)

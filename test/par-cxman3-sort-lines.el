;;; -*- lexical-binding: t; -*-
(defun cxman3-sort-lines-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (cdr err)))))
(prin1 (with-temp-buffer
         (insert "b\na\nc\n")
         (let ((result (sort-lines nil (point-min) (point-max))))
           (list result (buffer-string)))))
(terpri)
(prin1 (with-temp-buffer
         (insert "z\ny\nx\n")
         (let ((result (sort-lines t (point-min) (point-max))))
           (list result (buffer-string)))))
(terpri)
(prin1 (cxman3-sort-lines-capture (lambda () (sort-lines))))
(terpri)

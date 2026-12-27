;;; -*- lexical-binding: t; -*-
(defun cxman3-enslines-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (cdr err)))))
(prin1 (with-temp-buffer
         (insert "a")
         (list (ensure-empty-lines 2) (buffer-string))))
(terpri)
(prin1 (with-temp-buffer
         (insert "a\n\n\n")
         (list (ensure-empty-lines 1) (buffer-string))))
(terpri)
(prin1 (cxman3-enslines-capture (lambda () (ensure-empty-lines "bad"))))
(terpri)

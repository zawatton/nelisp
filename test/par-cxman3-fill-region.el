;;; -*- lexical-binding: t; -*-
(defun par-cxman3-fill-run (text)
  (let ((fill-column 12))
    (with-temp-buffer
      (insert text)
      (fill-region (point-min) (point-max))
      (buffer-string))))
(prin1 (list (par-cxman3-fill-run "alpha beta gamma delta")
             (par-cxman3-fill-run "")
             (condition-case e (fill-region 1 2 nil nil nil nil)
               (error (cons 'error e)))))
(terpri)

(defun cxman3-buffer-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(let ((rows
       (with-temp-buffer
         (insert "aλc")
         (list (buffer-size) (point) (point-min) (point-max)
               (buffer-substring 1 4)
               (buffer-substring-no-properties 2 4)
               (cxman3-buffer-capture (lambda () (buffer-substring 4 1)))
               (cxman3-buffer-capture (lambda () (buffer-substring "x" 2)))))))
  (prin1 rows)
  (terpri)
  (with-temp-buffer
    (insert "aλc")
    (narrow-to-region 2 4)
    (prin1 (list (buffer-size) (point-min) (point-max)
                 (buffer-substring (point-min) (point-max))))
    (terpri)))

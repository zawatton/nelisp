(defun cxman3-delete-extract-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "aλbc")
  (prin1 (list (delete-and-extract-region 2 4) (buffer-string)
               (point-min) (point-max)))
  (terpri))
(with-temp-buffer
  (insert "abc")
  (prin1 (list (delete-and-extract-region 2 2) (buffer-string)
               (cxman3-delete-extract-capture
                (lambda () (delete-and-extract-region "x" 2)))))
  (terpri))

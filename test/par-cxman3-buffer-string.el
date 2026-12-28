(defun cxman3-buffer-string-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "aλbc")
  (prin1 (list (buffer-string)
               (cxman3-buffer-string-capture (lambda () (buffer-string 1)))))
  (terpri))
(with-temp-buffer
  (prin1 (list (buffer-string)))
  (terpri))

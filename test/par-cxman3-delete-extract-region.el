(defun cxman3-delete-extract-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "aλbc")
  (let ((deleted (delete-and-extract-region 2 4))
        (after (buffer-string)))
    (prin1 (list deleted after
                 (delete-and-extract-region 2 1)
                 (buffer-string)
                 (cxman3-delete-extract-capture (lambda () (delete-and-extract-region "x" 2)))
                 (cxman3-delete-extract-capture (lambda () (delete-and-extract-region 1 99)))
                 (cxman3-delete-extract-capture (lambda () (delete-and-extract-region)))))
    (terpri)))

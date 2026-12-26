(defun cxman3-buffer-end-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "aλbc")
  (goto-char 2)
  (prin1 (list (buffer-end 1) (buffer-end -1) (buffer-end 0)
               (cxman3-buffer-end-capture (lambda () (buffer-end "x")))))
  (terpri))

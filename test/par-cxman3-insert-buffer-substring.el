(defun cxman3-insert-buffer-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(let ((source (get-buffer-create "*cxman3-source*")))
  (with-current-buffer source
    (erase-buffer)
    (insert "aλbc"))
  (with-temp-buffer
    (insert "X")
    (insert-buffer-substring source 2 4)
    (prin1 (list (buffer-string)
                 (cxman3-insert-buffer-capture
                  (lambda () (insert-buffer-substring 7)))
                 (cxman3-insert-buffer-capture
                  (lambda () (insert-buffer-substring source 3 2)))))
    (terpri))
  (kill-buffer source))

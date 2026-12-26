(defun cxman3-word-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "one λtwo, three")
  (goto-char (point-min))
  (let ((first (list (forward-word 1) (point))))
    (let ((second (list (forward-word 1) (point))))
      (let ((back (list (backward-word 1) (point))))
        (prin1 (list first second back
                     (cxman3-word-capture (lambda () (forward-word "x")))
                     (list (forward-word 0) (point))))
        (terpri)))))
(with-temp-buffer
  (insert "a b c")
  (goto-char (point-max))
  (prin1 (list (backward-word -1) (point)))
  (terpri))

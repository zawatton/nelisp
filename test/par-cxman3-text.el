(defun cxman3-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(let ((rows
       (with-temp-buffer
         (insert "aλ")
         (list
          (char-after 0) (char-after 1) (char-after 2) (char-after 3)
          (char-after -1) (cxman3-capture (lambda () (char-after 1.5)))
          (char-before 0) (char-before 1) (char-before 2) (char-before 3)
          (char-before -1) (cxman3-capture (lambda () (char-before "x")))))))
  (prin1 rows)
  (terpri)
  (with-temp-buffer
    (insert "aλ")
    (let ((m (copy-marker 3)))
      (prin1 (list (char-before m) (char-after m)))
      (terpri)))
  (with-temp-buffer
    (insert "aλ")
    (narrow-to-region 2 3)
    (prin1 (list (char-before (point-min)) (char-before (point-max))
                 (char-after (point-min)) (char-after (point-max))))
    (terpri)))

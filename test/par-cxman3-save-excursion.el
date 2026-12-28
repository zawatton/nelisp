(defun cxman3-save-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "aλbc")
  (goto-char 2)
  (let ((saved (save-excursion (goto-char (point-max)) (point)))
        (empty (save-excursion)))
    (prin1 (list saved empty (point)
                 (cxman3-save-capture
                  (lambda () (save-excursion (goto-char 1) (error "stop"))))
                 (point)))
    (terpri)))

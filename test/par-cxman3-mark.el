(defun cxman3-mark-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "abc")
  (set-mark 2)
  (prin1 (list (mark) (marker-position (mark-marker))
               (eq (marker-buffer (mark-marker)) (current-buffer)) mark-active
               (cxman3-mark-capture (lambda () (mark 1)))
               (cxman3-mark-capture (lambda () (set-mark "x")))))
  (terpri))

(defun cxman3-remove-list-properties-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "abc")
  (set-text-properties 1 4 '(face bold help-echo "hint"))
  (let ((before (text-properties-at 2))
        (result (remove-list-of-text-properties 1 3 '(face help-echo)))
        (after (text-properties-at 2)))
    (prin1 (list before result after
                 (cxman3-remove-list-properties-capture
                  (lambda () (remove-list-of-text-properties 1 3 9)))
                 (cxman3-remove-list-properties-capture
                  (lambda () (remove-list-of-text-properties 1 3)))
                 (cxman3-remove-list-properties-capture
                  (lambda () (remove-list-of-text-properties)))) )
    (terpri)))

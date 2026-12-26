(defun cxman3-textprop-mutate-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "abcd")
  (set-text-properties 1 4 '(face bold))
  (let ((oldprops (text-properties-at 2)))
    (add-text-properties 2 4 '(help-echo "hint"))
    (let ((added (text-properties-at 3)))
      (remove-text-properties 2 3 '(face nil))
      (prin1 (list oldprops added (text-properties-at 2) (text-properties-at 3)
                   (cxman3-textprop-mutate-capture
                    (lambda () (set-text-properties 1 2 7)))))
      (terpri))))

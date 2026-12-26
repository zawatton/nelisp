;; -*- lexical-binding: t; -*-
(defun cxman3-field-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "left mid right")
  (put-text-property 6 9 'field 'middle)
  (goto-char 7)
  (let ((inside (list (field-beginning) (field-end) (field-string))))
    (goto-char 4)
    (let ((outside (list (field-beginning) (field-end))))
      (goto-char 7)
      (let ((constrained (constrain-to-field 2 1 t)))
        (prin1 (list inside outside constrained
                     (cxman3-field-probe (lambda () (field-beginning 'bad)))
                     (cxman3-field-probe (lambda () (field-end 'bad)))
                     (cxman3-field-probe (lambda () (field-string 1)))))
        (terpri)))))

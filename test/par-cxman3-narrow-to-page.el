;; -*- lexical-binding: t; -*-
(defun cxman3-page-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err))))))
(with-temp-buffer
  (insert "first\n\f\nsecond\n\f\nthird\n")
  (goto-char 2)
  (let ((first (progn (narrow-to-page) (list (point-min) (point-max)
                                             (buffer-substring-no-properties
                                              (point-min) (point-max))))))
    (widen)
    (goto-char 10)
    (let ((second (progn (narrow-to-page 2) (list (point-min) (point-max)
                                                  (buffer-substring-no-properties
                                                   (point-min) (point-max))))))
      (widen)
      (goto-char 2)
      (prin1 (list first second
                   (cxman3-page-probe (lambda () (narrow-to-page 'bad)))
                   (cxman3-page-probe (lambda () (narrow-to-page 1 2)))))
      (terpri))))

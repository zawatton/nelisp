;; -*- lexical-binding: t; -*-
(defun cxman3-transpose-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "abcdef")
  (let ((normal (list (transpose-regions 1 3 4 6) (buffer-string))))
    (erase-buffer)
    (insert "abcdef")
    (let ((adjacent (list (transpose-regions 1 3 3 5) (buffer-string))))
      (erase-buffer)
      (insert "abcdef")
      (let ((empty (list (transpose-regions 2 2 5 6) (buffer-string))))
        (prin1 (list normal adjacent empty
                     (cxman3-transpose-probe (lambda () (transpose-regions 1 4 3 5)))
                     (cxman3-transpose-probe (lambda () (transpose-regions 1 3 4)))
                     (cxman3-transpose-probe (lambda () (transpose-regions 0 1 3 4)))))
        (terpri)))))

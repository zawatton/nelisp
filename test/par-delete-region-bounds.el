;;; par-delete-region-bounds.el --- out of range deletion and delete-char with kill -*- lexical-binding: t; -*-

(with-temp-buffer
  (insert "abc")
  (dolist (f '(delete-and-extract-region kill-region buffer-substring))
    (dolist (a '((2 -1) (-1 2) (1 9) (9 1)))
      (princ (format "%S %S %S\n" f a (condition-case e (apply f a) (error (cddr e))))))))

(defun row (f)
  (princ (format "%S %S %S\n" (condition-case e (funcall f) (error (cons (car e) (cddr e))))
                 (list (point) (buffer-string)) (car kill-ring))))

(with-temp-buffer
  (insert "abc")
  (goto-char 2)
  (row (lambda () (delete-char -3 t)))
  (row (lambda () (delete-char 5 t)))
  (row (lambda () (delete-char -1 t)))
  (row (lambda () (delete-char 0 t)))
  (row (lambda () (delete-char 1.5 t)))
  (row (lambda () (delete-char 'a)))
  (row (lambda () (delete-backward-char 3 t)))
  (row (lambda () (delete-forward-char 7 t)))
  (row (lambda () (delete-char 1 t))))

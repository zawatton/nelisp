;; -*- lexical-binding: t; -*-
(defun cxman3-blank-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err))))))
(with-temp-buffer
  (insert "one\n\n\n\ntwo\n")
  (goto-char 6)
  (let ((middle (list (delete-blank-lines) (buffer-string) (point))))
    (erase-buffer)
    (insert "one\n\ntwo")
    (goto-char 2)
    (let ((nonblank (list (delete-blank-lines) (buffer-string))))
      (erase-buffer)
      (insert "one\n\n")
      (goto-char (point-max))
      (let ((edge (list (delete-blank-lines) (buffer-string))))
        (prin1 (list middle nonblank edge
                     (cxman3-blank-probe (lambda () (delete-blank-lines 1)))))
        (terpri)))))

;; -*- lexical-binding: t; -*-
(defun cxman3-indent-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "alpha \n   beta\n gamma \n")
  (goto-char 10)
  (delete-indentation)
  (let ((joined (buffer-string)))
    (delete-trailing-whitespace)
    (prin1 (list joined (buffer-string)
                 (cxman3-indent-capture (lambda () (delete-indentation "x")))
                 (cxman3-indent-capture (lambda () (delete-trailing-whitespace "x")))))
    (terpri)))

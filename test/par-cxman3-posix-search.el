;; -*- lexical-binding: t; -*-
(defun cxman3-posix-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "xxabac yy")
  (goto-char 3)
  (prin1 (list (rx-to-string '(seq "a" (or "b" "c")))
               (posix-looking-at "a[bc]")
               (posix-string-match "a[bc]" "xxabac")
               (progn (goto-char 1) (posix-search-forward "a[bc]" nil t))
               (cxman3-posix-capture (lambda () (posix-string-match 4 "x")))
               (cxman3-posix-capture (lambda () (posix-looking-at "(")))
               (cxman3-posix-capture (lambda () (rx-to-string 'bad)))))
  (terpri))

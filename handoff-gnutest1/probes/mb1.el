;; -*- lexical-binding: t -*-
(dolist (f (list (lambda () (read-number "n: ")) (lambda () (read-string "s: ")) (lambda () (read-minibuffer "s: ")) (lambda () (read-from-minibuffer "s: ")) (lambda () (completing-read "a" '("a"))) (lambda () (read-buffer "a")) (lambda () (read-file-name "a")) (lambda () (yes-or-no-p "x? ")) (lambda () (y-or-n-p "x? ")) (lambda () (read-char "x")) (lambda () (read-key-sequence "x"))))
(with-temp-buffer (insert "hello world") (goto-char 4)
  (print (condition-case e (funcall f) (error e)))
  (print (list (current-buffer) (point) (minibuffer-depth)))))

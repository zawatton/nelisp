;;; par-looking-at-p-speed2.el --- regexp prefix matching shapes -*- lexical-binding: t; -*-
(defun lap2-row (name thunk)
  (princ (format "%s %S\n" name (condition-case e (funcall thunk) (error (list 'ERR (car e) (cdr e)))))))
(lap2-row "short ascii" (lambda () (with-temp-buffer (insert "abcdefgh") (goto-char 1) (looking-at-p "abc"))))
(lap2-row "long ascii" (lambda () (with-temp-buffer (insert (make-string 4096 ?a)) (goto-char 1) (looking-at-p "a+z?"))))
(lap2-row "multibyte" (lambda () (with-temp-buffer (insert "é🙂x") (goto-char 1) (looking-at-p "é."))))
(lap2-row "no match" (lambda () (with-temp-buffer (insert "abcdefgh") (goto-char 2) (looking-at-p "^a"))))
(lap2-row "invalid regexp" (lambda () (with-temp-buffer (insert "x") (goto-char 1) (looking-at-p "["))))

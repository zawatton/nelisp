;;; par-insert-speed2.el --- insertion and substitution behavior -*- lexical-binding: t; -*-
(defun ins2-row (name thunk) (princ (format "%s %S\n" name (condition-case e (funcall thunk) (error (list 'ERR (car e) (cdr e)))))))
(ins2-row "short ascii" (lambda () (with-temp-buffer (insert "abcd") (goto-char 3) (insert-and-inherit "XY") (buffer-string))))
(ins2-row "long ascii" (lambda () (with-temp-buffer (insert (make-string 2048 ?a)) (goto-char 1025) (insert-char ?z 3) (buffer-substring 1023 1030))))
(ins2-row "multibyte" (lambda () (with-temp-buffer (insert "é🙂x") (goto-char 2) (insert-and-inherit ?q) (buffer-string))))
(ins2-row "substitute" (lambda () (with-temp-buffer (insert "aéa") (subst-char-in-region 1 (point-max) ?a ?b) (buffer-string))))
(ins2-row "zero count" (lambda () (with-temp-buffer (insert "a") (insert-char ?x 0) (buffer-string))))
(ins2-row "type error" (lambda () (insert-char "x")))
(ins2-row "range error" (lambda () (with-temp-buffer (insert "abc") (subst-char-in-region 0 9 ?a ?b))))

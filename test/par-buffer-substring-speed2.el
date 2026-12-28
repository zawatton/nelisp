;;; par-buffer-substring-speed2.el --- substring boundaries and properties -*- lexical-binding: t; -*-
(defun bs2-row (name thunk) (princ (format "%s %S\n" name (condition-case e (funcall thunk) (error (list 'ERR (car e) (cdr e)))))))
(bs2-row "short ascii" (lambda () (with-temp-buffer (insert "abcdefgh") (put-text-property 2 4 'face 'bold) (list (buffer-substring 1 5) (buffer-substring-no-properties 1 5)))))
(bs2-row "long ascii" (lambda () (with-temp-buffer (insert (make-string 2048 ?a)) (list (length (buffer-substring 10 2000)) (length (buffer-substring-no-properties 10 2000))))))
(bs2-row "multibyte" (lambda () (with-temp-buffer (insert "é🙂xyz") (list (buffer-substring 1 4) (buffer-substring-no-properties 1 4)))))
(bs2-row "narrowing" (lambda () (with-temp-buffer (insert "abcdef") (narrow-to-region 2 5) (list (buffer-substring 2 5) (buffer-substring-no-properties 2 5)))))
(bs2-row "range error" (lambda () (with-temp-buffer (insert "abc") (buffer-substring 0 4))))

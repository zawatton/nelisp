;;; par-text-query-speed2.el --- text property query behavior -*- lexical-binding: t; -*-
(defun tq2-row (name thunk) (princ (format "%s %S\n" name (condition-case e (funcall thunk) (error (list 'ERR (car e) (cdr e)))))))
(tq2-row "short ascii" (lambda () (with-temp-buffer (insert "abcdefgh") (put-text-property 2 5 'face 'bold) (list (get-text-property 3 'face) (next-single-property-change 1 'face) (text-property-any 1 8 'face 'bold)))))
(tq2-row "long ascii" (lambda () (with-temp-buffer (insert (make-string 2048 ?a)) (put-text-property 100 200 'kind 'yes) (list (next-single-property-change 99 'kind) (text-property-any 1 300 'kind 'yes)))))
(tq2-row "multibyte" (lambda () (with-temp-buffer (insert "é🙂xyz") (put-text-property 2 4 'face 'bold) (list (get-text-property 3 'face) (next-single-property-change 1 'face)))))
(tq2-row "compare" (lambda () (with-temp-buffer (insert "abcdef") (compare-buffer-substrings (current-buffer) nil nil (current-buffer) 1 7))))
(tq2-row "invalid range" (lambda () (with-temp-buffer (insert "abc") (text-property-any 0 5 'face 'bold))))

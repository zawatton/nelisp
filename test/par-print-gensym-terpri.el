;;; -*- lexical-binding: t -*-
(defun p (x) (princ x) (terpri))
(let ((s (copy-sequence "abcdefghij")))
  (put-text-property 3 6 'bold t s) (put-text-property 7 9 'italic t s)
  (p (prin1-to-string s))
  (p (funcall (symbol-function 'prin1-to-string) s)))
(p (terpri nil t))
(with-temp-buffer (p (list (terpri (current-buffer) t) (progn (insert "a") (terpri (current-buffer) t)) (buffer-string))))
(let ((x (list (make-symbol "g1") (make-symbol "g2"))) (print-gensym t) (print-circle t) (print-continuous-numbering t) print-number-table)
  (p (prin1-to-string x)) (p (prin1-to-string (list (car x) 'a))))

(let ((print-level 4)) (p (prin1-to-string '(a (b (c (d (e))))))) (p (prin1-to-string (list 'a (list 'b (list 'c (list 'd (record 'r 1 2))))))))
(p (prin1-to-string (string-to-multibyte "a\377")))
(p (multibyte-string-p (prin1-to-string (intern (string-to-multibyte "a\377")))))

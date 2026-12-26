;;; par-subst-char-in-region-speed3.el --- substitution corners -*- lexical-binding: t; -*-
(defun sc3-row (name thunk)
  (princ (format "%s %S\n" name
                 (condition-case e (funcall thunk)
                   (error (list 'ERR (car e) (cdr e)))))))
(sc3-row "short ascii" (lambda ()
  (with-temp-buffer
    (insert "aabca")
    (let ((result (subst-char-in-region 1 (point-max) ?a ?z)))
      (list result (buffer-string) (point))))))
(sc3-row "long ascii" (lambda ()
  (with-temp-buffer
    (insert (make-string 4096 ?a))
    (let ((result (subst-char-in-region 1 (point-max) ?a ?z)))
      (list result (buffer-size) (char-after 1) (char-before (point-max)))))))
(sc3-row "multibyte same width" (lambda ()
  (with-temp-buffer
    (insert (make-string 64 ?é))
    (let ((result (subst-char-in-region 1 (point-max) ?é ?á)))
      (list result (buffer-size) (string-bytes (buffer-string)) (char-after 1))))))
(sc3-row "no match" (lambda ()
  (with-temp-buffer
    (insert "abc")
    (list (subst-char-in-region 1 (point-max) ?x ?y) (buffer-string)))))
(sc3-row "reverse marker bounds" (lambda ()
  (with-temp-buffer
    (insert "a\nb\na")
    (list (subst-char-in-region (copy-marker 6) (copy-marker 1) ?a ?z)
          (buffer-string)))))
(sc3-row "byte length error" (lambda ()
  (with-temp-buffer (insert "é") (subst-char-in-region 1 2 ?é ?a))))
(sc3-row "type error" (lambda ()
  (with-temp-buffer (insert "a") (subst-char-in-region 1 2 "a" ?b))))
(sc3-row "range error" (lambda ()
  (with-temp-buffer (insert "abc") (subst-char-in-region 0 9 ?a ?b))))

;;; -*- lexical-binding: t; -*-
(defun cxman3-subst-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (cdr err)))))
(prin1 (list
 (with-temp-buffer (insert "aéa") (let ((r (subst-char-in-region (point-min) (point-max) ?a ?x))) (list r (buffer-string))))
 (with-temp-buffer (insert "é🙂") (list (subst-char-in-region (point-min) (point-max) ?a ?b) (buffer-string)))
 (cxman3-subst-capture (lambda () (subst-char-in-region 1 2 "a" ?b)))
 (cxman3-subst-capture (lambda () (subst-char-in-region 1 2 ?a ?b nil t)))))
(terpri)

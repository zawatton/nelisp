;;; -*- lexical-binding: t -*-
;; `function' evaluates a leading (:documentation FORM).
(require 'cl-lib)
(defun par-doc-a () (:documentation (concat "de" "fun")) 'a)
(cl-defun par-doc-b () (:documentation (concat "cl-" "defun")) 'b)
(prin1 (list (documentation 'par-doc-a) (par-doc-a))) (terpri)
(prin1 (list (documentation 'par-doc-b) (par-doc-b))) (terpri)
(let* ((y "doc")
       (f (lambda (x) (:documentation (concat "l " y)) (list x y))))
  (prin1 (list (documentation f) (funcall f 1))) (terpri))
(let ((f (lambda () (:documentation (concat "only" "")))))
  (prin1 (list (documentation f) (funcall f))) (terpri))
(let ((f (lambda () (:documentation "lit") (interactive) 2)))
  (prin1 (list (documentation f) (funcall f) (commandp f))) (terpri))

;;; -*- lexical-binding: t -*-
;; `documentation' of a function that is native here and Lisp in GNU
;; does not signal `invalid-function'.
(dolist (f '(alist-get looking-at-p car))
  (prin1 (list f (let ((d (documentation f))) (or (null d) (stringp d)))))
  (terpri))
;; A doc reference with no file name is not evaluated.
(put 'par-doc-fn 'function-documentation '(nil . 17))
(defalias 'par-doc-fn (lambda () 1))
(prin1 (documentation 'par-doc-fn))
(terpri)

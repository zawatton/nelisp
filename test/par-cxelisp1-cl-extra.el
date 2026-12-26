;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defun cx-cl-extra (name fn)
  (condition-case err (princ (format "%s %S
" name (funcall fn)))
    (error (princ (format "%s (error %S %S)
" name (car err) (cdr err)))))
)

(cx-cl-extra "pairlis" (lambda () (cl-pairlis '(a b) '(1 2))))
(cx-cl-extra "pairlis vector short" (lambda () (cl-pairlis [a b] [1])))
(cx-cl-extra "pairlis empty" (lambda () (cl-pairlis nil nil)))
(cx-cl-extra "subst tree" (lambda () (cl-subst 'x 'a '(a (a . b) (c a)))))
(cx-cl-extra "subst test" (lambda () (cl-subst 0 1 '(1 2 1) :test #'=)))
(cx-cl-extra "subst dotted" (lambda () (cl-subst 'x 'a '(a . b))))
(cx-cl-extra "tree equal" (lambda () (list (cl-tree-equal '(a (b)) '(a (b))) (cl-tree-equal '(a (b)) '(a b)))))
(cx-cl-extra "delete duplicates" (lambda () (cl-delete-duplicates '(a b a c b) :test #'eq)))
(cx-cl-extra "delete duplicates from end" (lambda () (cl-delete-duplicates '(a b a c b) :test #'eq :from-end t)))
(cx-cl-extra "delete duplicates destructive" (lambda () (let ((x (list 'a 'b 'a 'c))) (list (cl-delete-duplicates x :test #'eq :from-end t) x))))

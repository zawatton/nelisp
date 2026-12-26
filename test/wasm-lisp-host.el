;;; -*- lexical-binding: t; -*-
;; Host imports and output: compared between GNU, NeLisp and the wasm module.
;; The wasm module imports each `nlw-import' from test/wasm-lisp-host.mjs.

(defmacro nlw-test (form)
  `(progn (prin1 (condition-case e ,form (error e))) (terpri)))
;; The declared types are checked the same way on both sides.
(defmacro nlw-import (name arguments _result &rest body)
  `(defun ,name ,(mapcar #'car arguments)
     ,@(mapcar (lambda (a)
                 (let ((predicate (if (eq (cadr a) 'integer) 'integerp 'stringp)))
                   `(unless (,predicate ,(car a))
                      (signal 'wrong-type-argument (list ',predicate ,(car a))))))
               arguments)
     ,@body))

(defvar host-log nil)

(nlw-import host-add ((a integer) (b integer)) integer (+ a b))
(nlw-import host-width ((s string)) integer (length s))
(nlw-import host-note ((s string) (n integer)) nil (ignore s n) nil)

(defun total (list)
  (let ((sum 0)) (dolist (x list sum) (setq sum (host-add sum x)))))

(nlw-test (host-add 2 3))
(nlw-test (host-add -7 3))
(nlw-test (total '(1 2 3 4 5)))
(nlw-test (host-width "héllo"))
(nlw-test (host-width (concat "ab" "c")))
(nlw-test (host-note "x" 1))
(nlw-test (host-add "a" 1))
(nlw-test (host-width 5))
(nlw-test (mapcar #'host-width '("a" "bb")))
(nlw-test (funcall #'host-add 1 2))
(nlw-test (condition-case e (host-add 1 'b) (wrong-type-argument (cdr e))))
(nlw-test (progn (princ "one ") (princ 2) (terpri) 'done))
(nlw-test (progn (prin1 '(a "b" [3])) (terpri) (princ '(a "b" [3])) (terpri) nil))
(nlw-test (list (princ 7) (prin1 "s")))
(nlw-test (message "to the echo area %d" 1))

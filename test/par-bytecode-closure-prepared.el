;;; par-bytecode-closure-prepared.el --- copies of a checked byte-code prototype  -*- lexical-binding: t; -*-
;; make-closure replaces the first constants of a prototype.  A copy must behave as a fresh
;; function does, also when a replaced constant is the table of a `switch'.
(defun pcp-make (a b) (byte-compile (lambda (x) (let ((y a)) (while (> y 0) (setq x (+ x b) y (1- y))) x))))
(defalias 'pcp-outer (byte-compile (lambda (a) (lambda (x) (let ((r nil)) (dotimes (i a) (push (+ i x) r)) r)))))
(dotimes (i 5) (princ (format "%S\n" (funcall (pcp-outer i) (* 10 i)))))
(dotimes (i 4) (princ (format "%S\n" (funcall (pcp-make i 3) 7))))
(let* ((sw (let ((byte-compile-jump-tables t)) (byte-compile '(lambda (x) (cond ((eq x 'a) 1) ((eq x 'b) 22) ((eq x 'c) 333) ((eq x 'd) 4444) (t 0))))))
       (k (aref sw 2)) (pos (let ((i 0)) (while (and (< i (length k)) (not (hash-table-p (aref k i)))) (setq i (1+ i))) i)))
  (princ (format "table %S\n" (< pos (length k))))
  (dolist (x '(a b c d e)) (princ (format "%S " (funcall sw x))))
  (terpri)
  ;; Replace every constant up to and including the table by its own value, then by an equal copy.
  (let* ((same (apply #'make-closure sw (append (substring k 0 (1+ pos)) nil)))
         (copy (apply #'make-closure sw (append (substring k 0 pos) (list (copy-hash-table (aref k pos)))))))
    (dolist (f (list same copy))
      (dolist (x '(a b c d e)) (princ (format "%S " (funcall f x))))
      (terpri))))
(let ((fns (mapcar #'pcp-outer '(1 2 3))))
  (garbage-collect)
  (princ (format "%S\n" (mapcar (lambda (f) (funcall f 100)) fns))))

;;; par-type-of-vectors.el --- type-of for vectors, primitives and conses in hot byte code -*- lexical-binding: t; -*-

;; The native `type-of' answers these kinds itself; vectors that stand for
;; another object (char-tables, processes) must keep their own type.

(defun par-tov (v)
  "The type of V asked 200 times in one loop; a list when the answers differ."
  (let ((i 0) (first (type-of v)) (seen nil))
    (while (< i 200)
      (let ((r (type-of v))) (unless (eq r first) (push r seen)))
      (setq i (1+ i)))
    (if seen (cons first seen) first)))
(byte-compile 'par-tov)

(dolist (v (list [] (vector) (vector nil) (vector t 1) (vector 1 2 3) (vector 1.5) (vector "a" "b")
                 (vector 'a 'b) (vector :key 1) (vector (list 1 2)) (vector (vector 1)) (vector (make-symbol "x"))
                 (vector (current-buffer)) (vector (symbol-function 'car)) (vector (lambda (x) x))
                 (vector most-positive-fixnum) (vector (1+ most-positive-fixnum)) (vector -1)
                 (vector (make-hash-table)) (make-vector 1000 'z) (vector 'vector) (vector 'string 1) (vector 'builtin 'car)))
  (princ (format "%S " (par-tov v))))
(terpri)
(dolist (v (list (make-char-table 'par-tov) (make-char-table 'par-tov 0) (make-syntax-table) (standard-syntax-table)
                 (standard-case-table) (make-bool-vector 0 nil) (make-bool-vector 70 t) (make-hash-table)
                 (record 'par-tov-r 1)))
  (princ (format "%S " (par-tov v))))
(terpri)
(let ((p (make-pipe-process :name "par-tov" :noquery t)))
  (princ (format "%S " (par-tov p)))
  (delete-process p)
  (princ (format "%S\n" (par-tov p))))
(dolist (f '(car cdr length aref type-of + eq funcall apply if quote let setq))
  (princ (format "%s=%S " f (par-tov (symbol-function f)))))
(terpri)
(dolist (v (list (cons 'a 1) (cons "builtin" 1) (cons (make-symbol "builtin") 1) (cons nil nil) (cons t 1) (cons 1.5 2)
                 (cons (list 'a) 1) (cons (vector 1) 1) (list 'lambda nil 1) (list 'closure nil 1) (cons (symbol-function 'car) 1)))
  (princ (format "%S " (par-tov v))))
(terpri)
;; Reached through the tree evaluator, funcall, apply and mapcar.
(princ (format "%S\n" (list (eval '(type-of (vector 'a 1)) t) (eval '(type-of (symbol-function 'car)) t)
                            (funcall 'type-of (vector 1)) (apply #'type-of (list (vector "s")))
                            (mapcar #'type-of (list [1] [a] (symbol-function 'cdr) (make-char-table 'x) "s" 'q 1 1.0)))))

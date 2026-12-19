;;; par-late-let-special.el --- a let whose variable turns special later -*- lexical-binding: t; -*-
;; NeLisp runs text-property reads, whose native rows bind `l', `lt' and `len'
;; inside a loop (late bindings); GNU runs a user let of the same name.  Each
;; line prints whether a variable watcher saw a dynamic binding.

(defvar par-ev nil)
(defun par-watch (sym _new op _where) (when (eq op 'let) (push sym par-ev)))
(defun par-run (sym)
  (setq par-ev nil)
  (if (fboundp 'nelisp--tp-find)
      (with-temp-buffer
        (insert (propertize "abcdef" 'face 'bold) "ghij")
        (get-text-property 3 'face) (put-text-property 2 4 'k 1)
        (next-single-property-change 1 'face) (get-char-property 8 'face))
    (eval `(let ((,sym 1)) ,sym) t))
  (and (memq sym par-ev) t))
(defun par-declare (sym) (eval `(defvar ,sym nil) t) (add-variable-watcher sym #'par-watch))

;; (a) special before the first call; the control is still lexical
(par-declare 'lt)
(prin1 (list (par-run 'lt) (par-run 'len))) (terpri)
;; (b) special between two calls
(par-declare 'len)
(prin1 (list (par-run 'len) (par-run 'lt))) (terpri)
;; (d) declared inside a loop, each round followed by a call
(prin1 (let (r) (dolist (s '(l ls)) (par-declare s) (push (par-run s) r)) (nreverse r))) (terpri)
;; (c) a callee that evals a defvar between two lets of one function
(defun par-callee (sym) (eval `(defvar ,sym nil) t) (add-variable-watcher sym #'par-watch))
(defun par-two-lets ()
  (setq par-ev nil)
  (let ((a 1)) (ignore a))
  (par-callee 'par-late)
  (let ((par-late 2)) (ignore par-late))
  (and (memq 'par-late par-ev) t))
(prin1 (par-two-lets)) (terpri)
;; (e) a closure captured before the variable became special
(prin1 (let ((cl (let ((par-q 1)) (lambda () par-q)))) (par-callee 'par-q) (funcall cl))) (terpri)
;; (f) back to lexical
(internal-make-var-non-special 'lt)
(prin1 (list (par-run 'lt) (par-run 'len))) (terpri)
;; a throw and an error leave the body: the value of a special survives
(defvar par-top 9)
(par-declare 'par-top)
(prin1 (list (catch 'par-z (let ((par-top 1)) (throw 'par-z par-top)))
             (condition-case nil (let ((par-top 2)) (error "boom")) (error par-top))
             par-top
             (catch 'par-z (let ((par-lex 3)) (throw 'par-z par-lex)))))
(terpri)

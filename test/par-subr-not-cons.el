;;; par-subr-not-cons.el --- a built-in function is no cons -*- lexical-binding: t; -*-
;; Every predicate and accessor on the value `symbol-function' gives for a
;; built-in, compared with GNU.

(defun par-subr--try (fn)
(require 'cl-lib)

  (condition-case e (let ((r (funcall fn))) r)
    (wrong-type-argument (list 'wrong-type-argument (nth 1 e)
                               (if (subr-primitive-p (nth 2 e))
                                   (prin1-to-string (nth 2 e))
                                 (nth 2 e))))
    (error (car e))))

(defun par-subr--row (label value)
  (princ (format "%s %S\n" label value)))

(dolist (name '(car consp mapcar))
  (let ((s (symbol-function name)))
    (dolist (p '(consp listp atom sequencep nlistp functionp symbolp stringp
                       vectorp arrayp recordp integerp numberp null subr-primitive-p
                       closurep hash-table-p keymapp char-table-p))
      (par-subr--row (format "%s %s" name p)
                     (par-subr--try (lambda () (and (funcall p s) t)))))
    (dolist (p '(car cdr car-safe cdr-safe length safe-length copy-sequence
                     reverse type-of cl-type-of proper-list-p))
      (par-subr--row (format "%s %s" name p)
                     (par-subr--try (lambda () (funcall p s)))))
    (dolist (ty '(cons list atom function subr sequence symbol vector
                       compiled-function))
      (par-subr--row (format "%s typep %s" name ty)
                     (par-subr--try (lambda () (cl-typep s ty)))))
    (par-subr--row (format "%s equal" name)
                   (list (equal s s) (equal s (list 'builtin name))
                         (equal s (symbol-function 'cdr))
                         (eq s (symbol-function name))
                         (= (sxhash-equal s) (sxhash-equal (symbol-function name)))))
    (par-subr--row (format "%s nth" name) (par-subr--try (lambda () (nth 0 s))))
    (par-subr--row (format "%s elt" name) (par-subr--try (lambda () (elt s 0))))
    (par-subr--row (format "%s memq" name) (par-subr--try (lambda () (memq 1 s))))
    (par-subr--row (format "%s setcar" name)
                   (par-subr--try (lambda () (setcar s 1))))
    (par-subr--row (format "%s print" name) (prin1-to-string s))
    (par-subr--row (format "%s format" name) (format "%s" (list s s)))))

;; The object is still a function wherever a function goes.
(let ((car-fn (symbol-function 'car)))
  (par-subr--row "call"
                 (list (funcall car-fn '(1 2)) (apply car-fn '((3 4)))
                       (mapcar car-fn '((5) (6)))
                       (func-arity car-fn) (subr-name car-fn) (subr-arity car-fn)
                       (functionp car-fn) (commandp car-fn)))
  (fset 'par-subr-alias car-fn)
  (par-subr--row "alias" (list (funcall 'par-subr-alias '(7))
                               (eq (symbol-function 'par-subr-alias) car-fn)
                               (and (documentation 'par-subr-alias) t))))

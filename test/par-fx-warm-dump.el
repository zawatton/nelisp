;;; par-fx-warm-dump.el --- Baked FX records and redefinition -*- lexical-binding: t; -*-

(require 'cl-seq)
(require 'help)
(require 'rx)

;; On a baked NeLisp image this check runs before invoking the warm functions.
;; It fails on the old image even though its first calls yield the same values.
(when (and (fboundp 'nemacs-runtime-dump-reinit)
           (boundp 'nelisp--fx-table))
  (dolist (name '(cl-delete help-function-arglist rx--generate-alt))
    (let ((fn (nelisp--closure-cons (symbol-function name))))
      (unless (and (eq (car-safe fn) 'closure)
                   (vectorp (gethash (nthcdr 3 fn) nelisp--fx-table)))
        (error "Missing baked FX record for %S" name)))))

(defun par-fx-warm-call ()
  (help-function-arglist '(lambda (x &optional y) x)))

(prin1 (list (cl-delete 'b (list 'a 'b 'c))
             (par-fx-warm-call)
             (rx--generate-alt nil '((97 . 99)) nil)))
(terpri)

(let ((original (symbol-function 'help-function-arglist)))
  (unwind-protect
      (progn
        (fset 'help-function-arglist (lambda (&rest _) 'replacement))
        (prin1 (list (par-fx-warm-call) (par-fx-warm-call)))
        (terpri))
    (fset 'help-function-arglist original)))
(prin1 (par-fx-warm-call))
(terpri)

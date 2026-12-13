;;; par-fx-warm-dump.el --- Baked FX records and redefinition -*- lexical-binding: t; -*-

(require 'cl-seq)
(require 'help)
(require 'rx)

;; On a baked NeLisp image this check runs before invoking the warm functions.
;; It fails on the old image even though its first calls yield the same values.
(when (and (fboundp 'nemacs-runtime-dump-reinit)
           (boundp 'nelisp--fx-table))
  (dolist (name '(cl-delete help-function-arglist rx--generate-alt))
    (let* ((fn (nelisp--closure-cons (symbol-function name)))
           (record (and (eq (car-safe fn) 'closure)
                        (gethash (nthcdr 3 fn) nelisp--fx-table))))
      (unless (vectorp record)
        (error "Missing baked FX record for %S" name))
      (when (eq name 'rx--generate-alt)
        (unless (seq-some (lambda (op)
                            (and (vectorp op) (> (length op) 0)
                                 (or (eq (aref op 0) 'nelisp--fx-marker-lambda)
                                     ;; Native rows keep a template with the
                                     ;; nested closure's compiled body.
                                     (and (<= (aref record 1) -16)
                                          (= (length op) 5)
                                          (eq (aref op 0) 'nelisp--fx-closure-template)
                                          (vectorp
                                           (gethash (cdr (aref op 3))
                                                    nelisp--fx-table))))))
                          (aref record 0))
          (error "Missing prepared closure in baked FX record for %S" name))))))

(defun par-fx-warm-call ()
  (help-function-arglist '(lambda (x &optional y) x)))

(prin1 (list (cl-delete 'b (list 'a 'b 'c))
             (par-fx-warm-call)
             (rx--generate-alt nil '((97 . 99)) nil)))
(terpri)

(prin1 (list 'rx-alternatives
             (rx--generate-alt nil '((97 . 97)) nil)
             (rx--generate-alt t nil '(digit))
             (rx--generate-alt nil '((97 . 99)) '(digit))))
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

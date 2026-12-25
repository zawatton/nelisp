;;; par-call-edge-eviction.el --- Call a closure after FX eviction -*- lexical-binding: t; -*-

(eval '(defun par-call-edge-eviction-callee () (identity 'before)) t)
(eval '(defun par-call-edge-eviction-invoke (function) (funcall function)) t)

(let* ((callee (symbol-function 'par-call-edge-eviction-callee))
       (fx (fboundp 'nelisp--fx-register))
       (body (if fx
                 (nthcdr 3 (nelisp--closure-cons callee))
               (aref callee 1))))
  (when fx
    (nelisp--fx-register 'par-call-edge-eviction-callee)
    (nelisp--fx-register 'par-call-edge-eviction-invoke)
    ;; Cover eviction of an admitted callee as well as an ordinary lookup.
    (par-call-edge-eviction-invoke callee)
    (par-call-edge-eviction-invoke callee))
  (prin1 (par-call-edge-eviction-invoke callee))
  (terpri)
  (when fx
    (unless (vectorp (gethash body nelisp--fx-table))
      (error "FX record was not installed"))
    ;; Use the public hash operation, which does not mark the old record
    ;; retired. The closure and its body cons keep their identities.
    (remhash body nelisp--fx-table))
  (setcar body '(identity 'after))
  (prin1 (par-call-edge-eviction-invoke callee))
  (terpri)
  (when fx
    ;; Clear any anonymous first-call countdown before explicit registration.
    (nelisp--fx-retire body)
    (nelisp--fx-register 'par-call-edge-eviction-callee)
    (unless (vectorp (gethash body nelisp--fx-table))
      (error "FX record was not rebuilt")))
  (prin1 (par-call-edge-eviction-invoke callee))
  (terpri))

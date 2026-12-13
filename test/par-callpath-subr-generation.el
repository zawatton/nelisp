;;; par-callpath-subr-generation.el --- Live fixed-arity Subr aliases -*- lexical-binding: t; -*-

(require 'nadvice)

(defalias 'par-callpath-subr-alias 'hash-table-count)

(defun par-callpath-subr-fx (table)
  (par-callpath-subr-alias table))

(defconst par-callpath-subr-bytecode
  (make-byte-code 514 (unibyte-string 33 135) [] 3))

(defun par-callpath-subr-advice (count)
  (+ 100 count))

(defun par-callpath-subr-probe (table)
  (list (funcall par-callpath-subr-bytecode 'par-callpath-subr-alias table)
        (par-callpath-subr-fx table)))

(when (fboundp 'nelisp--fx-register)
  (nelisp--fx-register 'par-callpath-subr-fx)
  (let* ((definition (nelisp--closure-cons (symbol-function 'par-callpath-subr-fx)))
         (record (gethash (nthcdr 3 definition) nelisp--fx-table)))
    (unless (and (vectorp record) (>= (aref record 1) 0))
      (error "Expected an FX caller"))))

(let ((table (make-hash-table))
      (original (symbol-function 'hash-table-count))
      arity)
  (puthash 'key 'value table)
  (unwind-protect
      (progn
        (par-callpath-subr-probe table)
        (prin1 (list 'warm (par-callpath-subr-probe table)))
        (terpri)
        (garbage-collect)
        (prin1 (list 'after-gc (par-callpath-subr-probe table)))
        (terpri)
        (advice-add 'hash-table-count :filter-return #'par-callpath-subr-advice)
        (prin1 (list 'advice (par-callpath-subr-probe table)))
        (terpri)
        (advice-remove 'hash-table-count #'par-callpath-subr-advice)
        (prin1 (list 'removed (par-callpath-subr-probe table)))
        (terpri)
        (fset 'hash-table-count (byte-compile (lambda (_table extra) extra)))
        (setq arity
              (list 'changed-arity
                    (condition-case err
                        (funcall par-callpath-subr-bytecode 'par-callpath-subr-alias table)
                      (wrong-number-of-arguments (car err)))
                    (condition-case err (par-callpath-subr-fx table)
                      (wrong-number-of-arguments (car err)))
                    (funcall 'par-callpath-subr-alias table 'two))))
    (advice-remove 'hash-table-count #'par-callpath-subr-advice)
    (fset 'hash-table-count original))
  (prin1 arity)
  (terpri)
  (prin1 (list 'restored (par-callpath-subr-probe table)))
  (terpri))

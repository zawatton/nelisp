;;; par-call-edge-table-rebind.el --- Replace the table with a warm callee -*- lexical-binding: t; -*-

(eval '(defun par-call-edge-table-callee () 'original) t)
(eval '(defun par-call-edge-table-probe () 'replacement) t)

(let* ((callee (symbol-function 'par-call-edge-table-callee))
       (invoke (byte-compile '(lambda (fn) (funcall fn)))))
  (if (fboundp 'nelisp--fx-register)
      (let* ((table nelisp--fx-table)
             (body (nthcdr 3 (nelisp--closure-cons callee))))
        (nelisp--fx-register 'par-call-edge-table-callee)
        (nelisp--fx-register 'par-call-edge-table-probe)
        (let* ((original (gethash body table))
               (probe (symbol-function 'par-call-edge-table-probe))
               (replacement (gethash (nthcdr 3 (nelisp--closure-cons probe)) table)))
          (unless (and (vectorp original) (vectorp replacement))
            (error "Missing FX records"))
          (unwind-protect
              (progn
                (puthash body replacement table)
                (prin1 (funcall invoke callee))
                (terpri)
                (funcall invoke callee)
                ;; The immediate store does not touch the arena escape counter.
                (set 'nelisp--fx-table nil)
                (prin1 (funcall invoke callee))
                (terpri))
            (set 'nelisp--fx-table table)
            (puthash body original table))))
    (prin1 (funcall invoke (symbol-function 'par-call-edge-table-probe)))
    (terpri)
    (prin1 (funcall invoke callee))
    (terpri)))

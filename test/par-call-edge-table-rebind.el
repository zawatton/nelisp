;;; par-call-edge-table-rebind.el --- Replace the table with a warm callee -*- lexical-binding: t; -*-

(defvar nelisp--fx-table)

(eval '(defun par-call-edge-table-callee () 'original) t)
(eval '(defun par-call-edge-table-probe () 'replacement) t)

(let* ((callee (symbol-function 'par-call-edge-table-callee))
       (rebind (byte-compile
                '(lambda (fn)
                   (let ((before (funcall fn)))
                     ;; The immediate store does not advance the escape counter.
                     (setq nelisp--fx-table nil)
                     (list before (funcall fn)))))))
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
                ;; Admit the callee before testing the invalidating store.
                (funcall callee)
                (funcall callee)
                (prin1 (funcall rebind callee))
                (terpri))
            (set 'nelisp--fx-table table)
            (puthash body original table))))
    (prin1 (list (par-call-edge-table-probe) (funcall callee)))
    (terpri)))

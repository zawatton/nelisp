;;; par-fx-subr-argv-cache.el --- Resolved Subr argv callout and live state -*- lexical-binding: t; -*-

(defvar par-fx-subr-argv-cache-value nil)
(defun par-fx-subr-argv-cache-target (name) (make-symbol name))
(defun par-fx-subr-argv-cache-caller (name)
  (par-fx-subr-argv-cache-target name))

;; The generic FX CALL must resolve this symbol at each call. Confirm its
;; emitted call site exists on NeLisp so this fixture covers the resolved-Subr
;; route before the target is redefined as a closure.
(when (fboundp 'nelisp--fx-register)
  (unless (subrp (symbol-function 'make-symbol))
    (error "Expected make-symbol to be a Subr target"))
  (nelisp--fx-register 'par-fx-subr-argv-cache-caller)
  (let* ((fn (nelisp--closure-cons (symbol-function 'par-fx-subr-argv-cache-caller)))
         (body (nthcdr 3 fn))
         (record (gethash body nelisp--fx-table))
         (code (and (vectorp record) (aref record 0)))
         (call-site nil))
    (unless (and (vectorp code) (integerp (aref record 1))
                 (>= (aref record 1) 0))
      (error "Expected an FX record with nonnegative nlocals"))
    (let ((i 0))
      (while (< (+ i 2) (length code))
        (when (and (integerp (aref code i)) (= (aref code i) 16)
                   (vectorp (aref code (1+ i)))
                   (eq (aref (aref code (1+ i)) 0) 'par-fx-subr-argv-cache-target))
          (setq call-site t))
        (setq i (1+ i))))
    (unless call-site (error "Expected FX CALL site for live target"))))

(let ((buffer (generate-new-buffer " *par-fx-subr-argv-cache*"))
      (caller #'par-fx-subr-argv-cache-caller)
      (old (symbol-function 'par-fx-subr-argv-cache-target)))
  (unwind-protect
      (progn
        (fset 'par-fx-subr-argv-cache-target 'make-symbol)
        (with-current-buffer buffer
          (setq-local par-fx-subr-argv-cache-value 'first)
          (let ((before (funcall caller "fx-cache")))
            (fset 'par-fx-subr-argv-cache-target
                  (lambda (name) (list 'redefined name par-fx-subr-argv-cache-value)))
            (prin1 (list before
                         (funcall caller "fx-cache")
                         (with-temp-buffer
                           (setq-local par-fx-subr-argv-cache-value 'other)
                           (funcall caller "fx-cache"))))
            (terpri))))
    (fset 'par-fx-subr-argv-cache-target old)
    (kill-buffer buffer)))

;;; par-fx-callout-live.el --- FX call-out live cell and buffer state -*- lexical-binding: t; -*-

(defvar par-fx-callout-live-value nil)
(defun par-fx-callout-live-target () 'original)
(defun par-fx-callout-live-caller () (par-fx-callout-live-target))

;; Register the named caller and verify that the fixture takes the FX path on
;; NeLisp: a regular local count and a generic CALL (opcode 16) for TARGET.
(when (fboundp 'nelisp--fx-register)
  (nelisp--fx-register 'par-fx-callout-live-caller)
  (let* ((fn (nelisp--closure-cons (symbol-function 'par-fx-callout-live-caller)))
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
                   (eq (aref (aref code (1+ i)) 0) 'par-fx-callout-live-target))
          (setq call-site t))
        (setq i (1+ i))))
    (unless call-site (error "Expected FX CALL site for live target"))))

(let ((buffer (generate-new-buffer " *par-fx-callout-live*"))
      (caller #'par-fx-callout-live-caller)
      (old (symbol-function 'par-fx-callout-live-target)))
  (unwind-protect
      (progn
        (fset 'par-fx-callout-live-target (lambda () par-fx-callout-live-value))
        (with-current-buffer buffer
          (setq-local par-fx-callout-live-value 'first)
          (let ((before (funcall caller)))
            (fset 'par-fx-callout-live-target
                  (lambda () (list 'redefined par-fx-callout-live-value)))
            (prin1 (list before (funcall caller)
                         (with-temp-buffer
                           (setq-local par-fx-callout-live-value 'other)
                           (funcall caller))))
            (terpri))))
    (fset 'par-fx-callout-live-target old)
    (kill-buffer buffer)))

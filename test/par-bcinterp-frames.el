;;; par-bcinterp-frames.el --- Bytecode call frame parity -*- lexical-binding: t; -*-

(require 'bytecomp)

;; Compile quoted lambdas at runtime so both GNU and NeLisp exercise explicit
;; GNU 31.1 bytecode rather than the loader's source evaluator.
(defun par-bci-compiled (form)
  (let ((old-warnings byte-compile-warnings))
    (unwind-protect
        (progn
          (setq byte-compile-warnings nil)
          (let ((fn (byte-compile form)))
            (unless (byte-code-function-p fn)
              (error "expected GNU bytecode: %S" form))
            fn))
      (setq byte-compile-warnings old-warnings))))

(defun par-bci-fixed0 () :zero)
(defun par-bci-fixed2 (a b) (list a b))
(defun par-bci-optional (&optional a b) (list a b))
(defun par-bci-rest (&rest xs) xs)
(fset 'par-bci-fixed0 (par-bci-compiled '(lambda () :zero)))
(fset 'par-bci-fixed2 (par-bci-compiled '(lambda (a b) (list a b))))
(fset 'par-bci-optional
      (par-bci-compiled '(lambda (&optional a b) (list a b))))
(fset 'par-bci-rest (par-bci-compiled '(lambda (&rest xs) xs)))

(let ((caller (par-bci-compiled
               '(lambda ()
                  (list (par-bci-fixed0) (par-bci-fixed2 'a 'b)
                        (par-bci-optional) (par-bci-optional 'a)
                        (par-bci-optional 'a 'b)
                        (par-bci-rest) (par-bci-rest 'a 'b))))))
  (prin1 (list (byte-code-function-p caller) (funcall caller)))
  (terpri))

(let ((bad0 (par-bci-compiled '(lambda () (par-bci-fixed2))))
      (bad3 (par-bci-compiled '(lambda () (par-bci-fixed2 'a 'b 'c))))
      (bad-opt (par-bci-compiled '(lambda () (par-bci-optional 'a 'b 'c))))
      (bad-rest (par-bci-compiled '(lambda () (par-bci-rest 'a 'b 'c)))))
  (prin1 (list
          (condition-case e (funcall bad0) (wrong-number-of-arguments (car e)))
          (condition-case e (funcall bad3) (wrong-number-of-arguments (car e)))
          (condition-case e (funcall bad-opt) (wrong-number-of-arguments (car e)))
          (funcall bad-rest)))
  (terpri))

(defvar par-bci-dynamic 'outside)
(defvar par-bci-signal-cleanup nil)
(defvar par-bci-throw-cleanup nil)
(defun par-bci-signal ()
  (let ((par-bci-dynamic 'inside))
    (unwind-protect (signal 'error '(expected))
      (setq par-bci-dynamic (list par-bci-dynamic)))))
(defun par-bci-throw ()
  (let ((par-bci-dynamic 'inside))
    (unwind-protect (throw 'par-bci-tag 'escaped)
      (setq par-bci-dynamic (list par-bci-dynamic)))))
(fset 'par-bci-signal
      (par-bci-compiled
       '(lambda ()
          (let ((par-bci-dynamic 'inside))
            (unwind-protect (signal 'error '(expected))
              (setq par-bci-signal-cleanup par-bci-dynamic))))))
(fset 'par-bci-throw
      (par-bci-compiled
       '(lambda ()
          (let ((par-bci-dynamic 'inside))
            (unwind-protect (throw 'par-bci-tag 'escaped)
              (setq par-bci-throw-cleanup par-bci-dynamic))))))
(let* ((signal-call (par-bci-compiled '(lambda () (par-bci-signal))))
       (throw-call (par-bci-compiled '(lambda () (par-bci-throw))))
       (outer (par-bci-compiled
               '(lambda (fn) (condition-case e (funcall fn)
                               (error (list (car e) (cadr e)))))))
       (signal-result (funcall outer signal-call))
       (after-signal par-bci-dynamic)
       (throw-result (catch 'par-bci-tag (funcall throw-call)))
       (after-throw par-bci-dynamic))
  (prin1 (list signal-result after-signal par-bci-signal-cleanup
               throw-result after-throw par-bci-throw-cleanup))
  (terpri))

;; A bytecode caller resolves the function cell at each call and sees a later
;; redefinition. The held function object continues to name the original.
(defun par-bci-redef (x) (list 'old x))
(fset 'par-bci-redef (par-bci-compiled '(lambda (x) (list 'old x))))
(let* ((caller (par-bci-compiled '(lambda (x) (par-bci-redef x))))
       (held (symbol-function 'par-bci-redef))
       (before (funcall caller 7)))
  (fset 'par-bci-redef (lambda (x) (list 'new x)))
  (prin1 (list before (funcall caller 7) (funcall held 7)))
  (terpri))

;; The interpreted bytecode reads the current buffer's local value and falls
;; back to the default in a second buffer.
(defvar par-bci-buffer-value 'default)
(let ((reader (par-bci-compiled '(lambda () par-bci-buffer-value)))
      (writer (par-bci-compiled '(lambda (value) (setq par-bci-buffer-value value))))
      (local (generate-new-buffer " *par-bci-local*"))
      (plain (generate-new-buffer " *par-bci-plain*")))
  (unwind-protect
      (progn
        (with-current-buffer local
          (setq-local par-bci-buffer-value 'local)
          (funcall writer 'changed)
          (prin1 (list (funcall reader) (default-value 'par-bci-buffer-value)))
          (terpri))
        (with-current-buffer plain
          (prin1 (list (funcall reader) (default-value 'par-bci-buffer-value)))
          (terpri)))
    (kill-buffer local)
    (kill-buffer plain)))

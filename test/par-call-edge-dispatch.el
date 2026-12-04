;;; par-call-edge-dispatch.el --- Call dispatch and unwind parity -*- lexical-binding: t; -*-

(require 'nadvice)
(require 'bytecomp)
(require 'backtrace)

(eval '(defun fxc-undef2 (x) (fxc-nothere2 x)) t)
(eval '(defun fxc-nothere2 (x) (list 'initial x)) t)
(eval '(defun call-edge-fx-entry (x) (fxc-nothere2 x)) t)
(defalias 'call-edge-byte-entry (byte-compile '(lambda (x) (fxc-nothere2 x))))
(defun call-edge-advice (original value) (cons 'advised (funcall original value)))
(defun call-edge-alias-callee (value) (list 'aliased value))
(defun call-edge-signal (value) (signal 'error (list value)))
(defun call-edge-throw (value) (throw 'call-edge-tag value))
(defun call-edge-recursion (i) (call-edge-recursion (1+ i)))

(when (fboundp 'nelisp--fx-register)
  (dolist (name '(fxc-undef2 fxc-nothere2 call-edge-fx-entry call-edge-signal
                 call-edge-throw call-edge-recursion))
    (nelisp--fx-register name)))

(defvar call-edge-frozen (symbol-function 'fxc-nothere2))

(defun call-edge-probe (phase)
  (prin1 (list phase (funcall call-edge-frozen 7) (call-edge-byte-entry 7) (call-edge-fx-entry 7)
               (fxc-undef2 7) (funcall 'fxc-nothere2 7) (apply 'fxc-nothere2 '(7))
               (mapcar 'fxc-nothere2 '(7 8)) (mapc 'fxc-nothere2 '(7 8))))
  (terpri))

(call-edge-probe 'initial)
(eval '(defun fxc-nothere2 (x) (list 'redefined x)) t)
(call-edge-probe 'defun)
(fset 'fxc-nothere2 (lambda (x) (list 'fset x)))
(call-edge-probe 'fset)
(defalias 'fxc-nothere2 'call-edge-alias-callee)
(call-edge-probe 'defalias)
(advice-add 'fxc-nothere2 :around #'call-edge-advice)
(call-edge-probe 'advice-add)
(advice-remove 'fxc-nothere2 #'call-edge-advice)
(call-edge-probe 'advice-remove)

(autoload 'call-edge-autoloaded
  (expand-file-name "fixtures/call-edge-autoload.el"
                    (file-name-directory load-file-name)))
(prin1 (list 'before-autoload (autoloadp (symbol-function 'call-edge-autoloaded))))
(terpri)
(prin1 (funcall 'call-edge-autoloaded 7))
(terpri)
(eval '(defun fxc-nothere2 (x) (interactive (list 8)) (list 'interactive x)) t)
(prin1 (list (funcall #'fxc-nothere2 7)
             (condition-case err (call-interactively #'fxc-nothere2) (error err))))
(terpri)

(defun call-edge-funcall-entry (x) (funcall 'fxc-nothere2 x))
(defun call-edge-apply-entry (x) (apply 'fxc-nothere2 (list x)))
(defun call-edge-mapcar-entry (x) (mapcar 'fxc-nothere2 (list x)))
(defun call-edge-mapc-entry (x) (mapc 'fxc-nothere2 (list x)))

(dolist (entry '(call-edge-byte-entry call-edge-fx-entry fxc-undef2 call-edge-funcall-entry
                 call-edge-apply-entry call-edge-mapcar-entry call-edge-mapc-entry))
  (let (cleanup)
    (fset 'fxc-nothere2 (symbol-function 'call-edge-throw))
    (prin1 (list entry (catch 'call-edge-tag
                         (unwind-protect (funcall entry 9) (setq cleanup 'throw-cleanup)))
                 cleanup))
    (terpri)
    (fset 'fxc-nothere2 (symbol-function 'call-edge-signal))
    (prin1 (list entry (condition-case err
                           (unwind-protect (funcall entry 9) (setq cleanup 'signal-cleanup))
                         (error err))
                 cleanup))
    (terpri)))
(prin1 (list 'shallow (funcall #'call-edge-alias-callee 0)))
(terpri)
(let ((max-lisp-eval-depth 100))
  (prin1 (condition-case err (call-edge-recursion 0) (error (car err))))
  (terpri))

(eval '(defun fxc-setq0 () 'before) t)
(when (fboundp 'nelisp--fx-register) (nelisp--fx-register 'fxc-setq0))
(let ((caller (byte-compile '(lambda () (fxc-setq0))))
      (old (symbol-function 'fxc-setq0)))
  (prin1 (list 'before-row (funcall caller)))
  (terpri)
  (eval '(defun fxc-setq0 () (setq)) t)
  (when (fboundp 'nelisp--fx-register)
    (nelisp--fx-register 'fxc-setq0)
    (let* ((body (nthcdr 3 (nelisp--closure-cons (symbol-function 'fxc-setq0))))
           (record (gethash body nelisp--fx-table)))
      (unless (and (vectorp record) (= (aref record 1) -1016))
        (error "Native row 1000 is absent"))))
  (prin1 (list 'after-row (funcall caller) (funcall old)))
  (terpri))

(eval '(defun fxc-nothere2 (_value)
         (let (operators)
           (dolist (frame (backtrace-frames))
             (let ((operator (nth 1 frame)))
               (when (memq operator '(fxc-undef2 fxc-nothere2 call-edge-fx-entry
                                      call-edge-byte-entry funcall apply mapcar mapc))
                 (push operator operators))))
           (prin1 (nreverse operators))
           (terpri)
           (error "probe-error")))
      t)

(let ((debug-on-error t))
  (dolist (entry '(call-edge-byte-entry call-edge-fx-entry fxc-undef2
                   call-edge-funcall-entry call-edge-apply-entry
                   call-edge-mapcar-entry call-edge-mapc-entry))
    (condition-case nil (funcall entry 7) (error nil))))

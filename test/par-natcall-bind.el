;;; par-natcall-bind.el --- Special bindings made by native code -*- lexical-binding: t; -*-

(setq native-comp-jit-compilation nil)
(if (fboundp 'nelisp--native-subr-create)
    (progn
      (require 'nelisp-comp)
      (unless (nelisp-comp--initialize-backend)
        (error "Cannot initialize the NeLisp native compiler")))
  (require 'comp))

(defvar par-natcall-bind-plain 1)
(defvar par-natcall-bind-void)
(defvar par-natcall-bind-auto 'global)
(make-variable-buffer-local 'par-natcall-bind-auto)
(defvar par-natcall-bind-some 'shared)
(defvar par-natcall-bind-base 'base)
(defvaralias 'par-natcall-bind-alias 'par-natcall-bind-base)
(defvar par-natcall-bind-watched 'start)
(defvar par-natcall-bind-log nil)

(defun par-natcall-bind-look (name)
  (if (boundp name) (symbol-value name) 'void))

;; Only the values: the runtime reports the operations `let' and `unlet' of
;; a native binding as `set', before and after this test's change.
(defun par-natcall-bind-record (_symbol new _operation _where)
  (push new par-natcall-bind-log))

(defun par-natcall-bind-plain-fn (value)
  (list (let ((par-natcall-bind-plain value))
          (par-natcall-bind-look 'par-natcall-bind-plain))
        (par-natcall-bind-look 'par-natcall-bind-plain)))

(defun par-natcall-bind-void-fn (value)
  (list (let ((par-natcall-bind-void value))
          (par-natcall-bind-look 'par-natcall-bind-void))
        (par-natcall-bind-look 'par-natcall-bind-void)))

(defun par-natcall-bind-auto-fn (value)
  (list (let ((par-natcall-bind-auto value))
          (par-natcall-bind-look 'par-natcall-bind-auto))
        (par-natcall-bind-look 'par-natcall-bind-auto)
        (default-value 'par-natcall-bind-auto)))

(defun par-natcall-bind-some-fn (value)
  (list (let ((par-natcall-bind-some value))
          (list (par-natcall-bind-look 'par-natcall-bind-some)
                (default-value 'par-natcall-bind-some)))
        (par-natcall-bind-look 'par-natcall-bind-some)
        (default-value 'par-natcall-bind-some)))

(defun par-natcall-bind-alias-fn (value)
  (list (let ((par-natcall-bind-alias value))
          (par-natcall-bind-look 'par-natcall-bind-base))
        (par-natcall-bind-look 'par-natcall-bind-alias)))

(defun par-natcall-bind-watched-fn (value)
  (let ((par-natcall-bind-watched value))
    (par-natcall-bind-look 'par-natcall-bind-watched)))

(defun par-natcall-bind-constant-fn (value)
  (condition-case err
      (let ((most-positive-fixnum value))
        (list 'bound most-positive-fixnum))
    (setting-constant (list 'refused (cadr err)))))

(defun par-natcall-bind-nested-fn (value)
  (let ((par-natcall-bind-plain value))
    (let ((par-natcall-bind-plain (1+ value))
          (par-natcall-bind-void value))
      (par-natcall-bind-look 'par-natcall-bind-plain))))

(defun par-natcall-bind-throw-fn (value)
  (let ((par-natcall-bind-plain value)
        (par-natcall-bind-void value))
    (throw 'par-natcall-bind (par-natcall-bind-look 'par-natcall-bind-plain))))

(defun par-natcall-bind-signal-fn (value)
  (let ((par-natcall-bind-plain value)
        (par-natcall-bind-void value))
    (signal 'error (list (par-natcall-bind-look 'par-natcall-bind-plain)))))

(defun par-natcall-bind-state ()
  (list (par-natcall-bind-look 'par-natcall-bind-plain)
        (par-natcall-bind-look 'par-natcall-bind-void)))

(let ((cache (make-temp-file "par-natcall-bind-" t)))
  (unwind-protect
      (progn
        (dolist (name '(par-natcall-bind-plain-fn par-natcall-bind-void-fn
                        par-natcall-bind-auto-fn par-natcall-bind-some-fn
                        par-natcall-bind-alias-fn par-natcall-bind-watched-fn
                        par-natcall-bind-constant-fn par-natcall-bind-nested-fn
                        par-natcall-bind-throw-fn par-natcall-bind-signal-fn))
          (unless (native-comp-function-p
                   (native-compile name (expand-file-name (format "%s.eln" name) cache)))
            (error "Expected native code for %s" name)))
        (prin1 (par-natcall-bind-plain-fn 2))
        (terpri)
        (prin1 (par-natcall-bind-void-fn 3))
        (terpri)
        (with-temp-buffer
          (prin1 (par-natcall-bind-auto-fn 'let))
          (setq par-natcall-bind-auto 'here)
          (prin1 (par-natcall-bind-auto-fn 'let))
          (terpri))
        (with-temp-buffer
          (setq-local par-natcall-bind-some 'local)
          (prin1 (par-natcall-bind-some-fn 'let))
          (terpri))
        (prin1 (par-natcall-bind-some-fn 'let))
        (terpri)
        (prin1 (par-natcall-bind-alias-fn 'through))
        (terpri)
        (add-variable-watcher 'par-natcall-bind-watched #'par-natcall-bind-record)
        (prin1 (par-natcall-bind-watched-fn 'bound))
        (remove-variable-watcher 'par-natcall-bind-watched #'par-natcall-bind-record)
        (prin1 (nreverse par-natcall-bind-log))
        (terpri)
        (prin1 (par-natcall-bind-constant-fn 1))
        (terpri)
        (prin1 (list (par-natcall-bind-nested-fn 5) (par-natcall-bind-state)))
        (terpri)
        (prin1 (list (catch 'par-natcall-bind (par-natcall-bind-throw-fn 7))
                     (par-natcall-bind-state)))
        (terpri)
        (prin1 (list (condition-case err (par-natcall-bind-signal-fn 8)
                       (error (cdr err)))
                     (par-natcall-bind-state)))
        (terpri)
        (let ((quit-flag nil))
          (prin1 (list (par-natcall-bind-plain-fn 9) quit-flag)))
        (terpri))
    (delete-directory cache t)))

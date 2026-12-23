;;; par-natcall-bind.el --- Native binding stack and exits -*- lexical-binding: t; -*-

(setq native-comp-jit-compilation nil)
(if (fboundp 'nelisp--native-subr-create)
    (progn
      (require 'nelisp-comp)
      (unless (nelisp-comp--initialize-backend)
        (error "Cannot initialize the NeLisp native compiler")))
  (require 'comp))

(defvar par-natcall-bind-value 'outside)
(defvaralias 'par-natcall-bind-alias 'par-natcall-bind-value)
(defvar par-natcall-bind-local 'default)

(defun par-natcall-bind-read ()
  (garbage-collect)
  par-natcall-bind-value)

(defun par-natcall-bind-normal (value)
  (let ((par-natcall-bind-value value))
    (list (par-natcall-bind-read)
          (let ((par-natcall-bind-value (list 'inner)))
            (par-natcall-bind-read))
          (par-natcall-bind-read))))

(defun par-natcall-bind-alias-value (value)
  (let ((par-natcall-bind-alias value))
    (par-natcall-bind-read)))

(defun par-natcall-bind-reenter (function value)
  (let ((par-natcall-bind-value 'bytecode))
    (list (funcall function value) par-natcall-bind-value)))

(defun par-natcall-bind-exit (mode value)
  (let ((par-natcall-bind-value value))
    (unwind-protect
        (progn
          (garbage-collect)
          (if mode
              (throw 'par-natcall-bind-tag (par-natcall-bind-read))
            (signal 'error (list (par-natcall-bind-read)))))
      (prin1 (list 'cleanup (par-natcall-bind-read)))
      (terpri))))

(defun par-natcall-bind-buffers (other)
  (let ((par-natcall-bind-local 'bound))
    (garbage-collect)
    (list par-natcall-bind-local
          (progn (set-buffer other) par-natcall-bind-local))))

(let ((cache (make-temp-file "par-natcall-bind-" t))
      (other (generate-new-buffer " *par-natcall-bind*"))
      events
      (watcher nil))
  (setq watcher
        (lambda (_symbol value operation _where)
          (garbage-collect)
          (push (list value operation) events)))
  (unwind-protect
      (progn
        (fset 'par-natcall-bind-read (byte-compile 'par-natcall-bind-read))
        (fset 'par-natcall-bind-reenter (byte-compile 'par-natcall-bind-reenter))
        (dolist (function '(par-natcall-bind-normal par-natcall-bind-alias-value
                            par-natcall-bind-exit par-natcall-bind-buffers))
          (unless (native-comp-function-p
                   (native-compile function (expand-file-name (format "%s.eln" function) cache)))
            (error "Expected native code for %s" function)))
        (prin1 (list (par-natcall-bind-normal (vector 'outer)) par-natcall-bind-value))
        (terpri)
        (prin1 (list (par-natcall-bind-alias-value (vector 'alias)) par-natcall-bind-value))
        (terpri)
        (prin1 (list (par-natcall-bind-reenter #'par-natcall-bind-normal [reentered])
                     par-natcall-bind-value))
        (terpri)
        (prin1 (list (catch 'par-natcall-bind-tag (par-natcall-bind-exit t (vector 'throw)))
                     par-natcall-bind-value))
        (terpri)
        (prin1 (list (condition-case error-data (par-natcall-bind-exit nil (vector 'signal))
                       (error error-data))
                     par-natcall-bind-value))
        (terpri)
        (with-current-buffer other (setq-local par-natcall-bind-local 'other))
        (with-temp-buffer
          (setq-local par-natcall-bind-local 'original)
          (let* ((source (current-buffer))
                 (values (par-natcall-bind-buffers other)))
            (prin1 (list values par-natcall-bind-local
                         (with-current-buffer source par-natcall-bind-local))))
          (terpri))
        (add-variable-watcher 'par-natcall-bind-value watcher)
        (prin1 (list (par-natcall-bind-normal (vector 'watched)) par-natcall-bind-value))
        (terpri)
        (remove-variable-watcher 'par-natcall-bind-value watcher)
        (prin1 (nreverse events))
        (terpri))
    (remove-variable-watcher 'par-natcall-bind-value watcher)
    (kill-buffer other)
    (delete-directory cache t)))

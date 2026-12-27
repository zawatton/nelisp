;;; par-natcall-varref.el --- Native reads of live variable cells -*- lexical-binding: t; -*-

(setq native-comp-jit-compilation nil)
(if (fboundp 'nelisp--native-subr-create)
    (progn
      (require 'nelisp-comp)
      (unless (nelisp-comp--initialize-backend)
        (error "Cannot initialize the NeLisp native compiler")))
  (require 'comp))

(defvar par-natcall-varref-value 'global)
(defvaralias 'par-natcall-varref-alias 'par-natcall-varref-value)

(defun par-natcall-varref-read (symbol)
  (garbage-collect)
  (let ((result (symbol-value symbol)))
    (garbage-collect)
    result))

(defun par-natcall-varref-literal ()
  (garbage-collect)
  par-natcall-varref-value)

(defun par-natcall-varref-bound (value)
  (let ((par-natcall-varref-alias (vector value)))
    (list (par-natcall-varref-literal)
          (par-natcall-varref-read 'par-natcall-varref-alias))))

(defun par-natcall-varref-reentry (value)
  (par-natcall-varref-bound value))

(defun par-natcall-varref-advice (original name)
  (if (eq name 'par-natcall-varref-value)
      'advised
    (funcall original name)))

(let ((cache (make-temp-file "par-natcall-varref-" t))
      (watcher (lambda (&rest _) (error "Read notified a variable watcher"))))
  (unwind-protect
      (progn
        (fset 'par-natcall-varref-bound (byte-compile 'par-natcall-varref-bound))
        (dolist (function '(par-natcall-varref-read par-natcall-varref-literal
                            par-natcall-varref-reentry))
          (unless (native-comp-function-p
                   (native-compile function (expand-file-name (format "%s.eln" function) cache)))
            (error "Expected native code for %s" function)))
        (prin1 (par-natcall-varref-bound (list 'bound)))
        (terpri)
        (prin1 (par-natcall-varref-reentry (list 'reentered)))
        (terpri)
        (add-variable-watcher 'par-natcall-varref-value watcher)
        (prin1 (list (par-natcall-varref-literal)
                     (par-natcall-varref-read 'par-natcall-varref-alias)))
        (terpri)
        (remove-variable-watcher 'par-natcall-varref-value watcher)
        (with-temp-buffer
          (setq-local par-natcall-varref-value (list 'local))
          (setq buffer-read-only t)
          (prin1 (list (par-natcall-varref-literal)
                       (par-natcall-varref-read 'par-natcall-varref-alias)
                       (par-natcall-varref-read 'buffer-read-only)))
          (terpri))
        (let ((distinct (make-symbol "par-natcall-varref-value")))
          (set distinct (vector 'distinct))
          (dolist (name (list nil t :keyword distinct (make-symbol "void") 17))
            (prin1 (condition-case data
                       (par-natcall-varref-read name)
                     (error data)))
            (terpri)))
        (advice-add 'symbol-value :around #'par-natcall-varref-advice)
        (unwind-protect
            (progn
              (prin1 (par-natcall-varref-read 'par-natcall-varref-value))
              (terpri))
          (advice-remove 'symbol-value #'par-natcall-varref-advice))
        (prin1 (par-natcall-varref-read 'par-natcall-varref-value))
        (terpri))
    (remove-variable-watcher 'par-natcall-varref-value watcher)
    (delete-directory cache t)))

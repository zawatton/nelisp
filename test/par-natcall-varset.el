;;; par-natcall-varset.el --- Native writes of live variable cells -*- lexical-binding: t; -*-

(setq native-comp-jit-compilation nil)
(if (fboundp 'nelisp--native-subr-create)
    (progn
      (require 'nelisp-comp)
      (unless (nelisp-comp--initialize-backend)
        (error "Cannot initialize the NeLisp native compiler")))
  (require 'comp))

(defvar par-natcall-varset-value 'global)
(defvaralias 'par-natcall-varset-alias 'par-natcall-varset-value)

(defun par-natcall-varset-write (value)
  (garbage-collect)
  (setq par-natcall-varset-value value)
  (garbage-collect)
  par-natcall-varset-value)

(defun par-natcall-varset-via-alias (value)
  (garbage-collect)
  (setq par-natcall-varset-alias value)
  (garbage-collect)
  par-natcall-varset-value)

(defun par-natcall-varset-in-binding (value)
  (let ((par-natcall-varset-value 'bound))
    (list (par-natcall-varset-write value) par-natcall-varset-value)))

(defun par-natcall-varset-forwarded (value)
  (setq buffer-read-only value)
  (garbage-collect)
  buffer-read-only)

(defun par-natcall-varset-stress ()
  "Check rooted assignments while forcing the next VM polls to collect."
  (let ((before (nelisp--debug-switch 72)))
    (unwind-protect
        (progn
          (dotimes (i 3)
            (let ((value (vector i)))
              (nelisp--debug-switch 32 3)
              (unless (eq value (par-natcall-varset-write value))
                (error "Native assignment lost its value during collection"))))
          (unless (> (nelisp--debug-switch 72) before)
            (error "Expected a collection during the assignment stress test")))
      (nelisp--debug-switch 5))))

(let* ((cache (make-temp-file "par-natcall-varset-" t))
       (events nil)
       (watcher (lambda (_symbol value operation where)
                  (garbage-collect)
                  (push (list value operation (and where (buffer-name where))) events))))
  (unwind-protect
      (progn
        (fset 'par-natcall-varset-in-binding (byte-compile 'par-natcall-varset-in-binding))
        (dolist (function '(par-natcall-varset-write par-natcall-varset-via-alias
                            par-natcall-varset-forwarded))
          (unless (native-comp-function-p
                   (native-compile function (expand-file-name (format "%s.eln" function) cache)))
            (error "Expected native code for %s" function)))
        (prin1 (par-natcall-varset-write (vector 'plain)))
        (terpri)
        (prin1 (list (par-natcall-varset-in-binding (list 'bound))
                     par-natcall-varset-value))
        (terpri)
        (add-variable-watcher 'par-natcall-varset-value watcher)
        (prin1 (par-natcall-varset-write (vector 'watched)))
        (terpri)
        (prin1 (par-natcall-varset-via-alias (vector 'alias)))
        (terpri)
        (remove-variable-watcher 'par-natcall-varset-value watcher)
        (prin1 (nreverse events))
        (terpri)
        (with-temp-buffer
          (setq-local par-natcall-varset-value 'local)
          (prin1 (list (par-natcall-varset-via-alias (list 'local-write))
                       (par-natcall-varset-forwarded t)))
          (terpri))
        (prin1 par-natcall-varset-value)
        (terpri)
        (when (fboundp 'nelisp--debug-switch)
          (par-natcall-varset-stress)))
    (remove-variable-watcher 'par-natcall-varset-value watcher)
    (delete-directory cache t)))

;;; par-natcall-native.el --- Native calls across compilation units -*- lexical-binding: t; -*-

(setq native-comp-jit-compilation nil)
(if (fboundp 'nelisp--native-subr-create)
    (progn
      (require 'nelisp-comp)
      (unless (nelisp-comp--initialize-backend)
        (error "Cannot initialize the NeLisp native compiler")))
  (require 'comp))

(defun par-natcall-native-external (value)
  (garbage-collect)
  (list 'first value
        (and (memq 'par-natcall-native-external (mapcar #'cadr (backtrace-frames))) t)))

(defun par-natcall-native-replacement (value)
  (garbage-collect)
  (list 'replacement value))

(defun par-natcall-native-caller (arg)
  (let ((root (cons arg (vector arg))))
    (list (par-natcall-native-external (vector root)) root)))

(defun par-natcall-native-signal (value)
  (garbage-collect)
  (signal 'error (list value)))

(defun par-natcall-native-arity (first second)
  (garbage-collect)
  (list first second))

(defun par-natcall-native-advice (original value)
  (cons 'advised (funcall original value)))

(let* ((cache (make-temp-file "par-natcall-native-" t))
       (source (expand-file-name "same-unit.el" cache))
       (output (expand-file-name "same-unit.eln" cache)))
  (unwind-protect
      (progn
        (with-temp-file source
          (insert ";;; -*- lexical-binding: t; -*-\n"
                  "(defun par-natcall-native-local (value)\n"
                  "  (garbage-collect) (list 'same-unit value))\n"
                  "(defun par-natcall-native-local-caller (value)\n"
                  "  (par-natcall-native-local (vector value)))\n"))
        (native-compile source output)
        (native-elisp-load output)
        (dolist (name '(par-natcall-native-external par-natcall-native-replacement
                       par-natcall-native-caller par-natcall-native-signal
                       par-natcall-native-arity))
          (unless (native-comp-function-p
                   (native-compile name (expand-file-name (format "%s.eln" name) cache)))
            (error "Expected native code for %s" name)))
        (prin1 (par-natcall-native-local-caller 'local))
        (terpri)
        (prin1 (par-natcall-native-caller 'outside))
        (terpri)
        (fset 'par-natcall-native-external (symbol-function 'par-natcall-native-replacement))
        (prin1 (par-natcall-native-caller 'changed))
        (terpri)
        (advice-add 'par-natcall-native-external :around #'par-natcall-native-advice)
        (prin1 (par-natcall-native-caller 'advice))
        (terpri)
        (advice-remove 'par-natcall-native-external #'par-natcall-native-advice)
        (fset 'par-natcall-native-external (symbol-function 'par-natcall-native-signal))
        (prin1 (condition-case data (par-natcall-native-caller 'signal)
                 (error data)))
        (terpri)
        (fset 'par-natcall-native-external (symbol-function 'par-natcall-native-arity))
        (prin1 (condition-case data (par-natcall-native-caller 'arity)
                 (wrong-number-of-arguments (list (car data) (nth 2 data)))))
        (terpri))
    (advice-remove 'par-natcall-native-external #'par-natcall-native-advice)
    (delete-directory cache t)))

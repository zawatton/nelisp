;;; par-natcall-bytecode.el --- Native calls with rooted bytecode operands -*- lexical-binding: t; -*-

(setq native-comp-jit-compilation nil)
(if (fboundp 'nelisp--native-subr-create)
    (progn
      (require 'nelisp-comp)
      (unless (nelisp-comp--initialize-backend)
        (error "Cannot initialize the NeLisp native compiler")))
  (require 'comp))

(defun par-natcall-bytecode-target (first &optional second)
  (garbage-collect)
  (list first second (and (memq 'par-natcall-bytecode-target
                                (mapcar #'cadr (backtrace-frames))) t)))

(defun par-natcall-bytecode-rest (first &rest more)
  (garbage-collect)
  (cons first more))

(defun par-natcall-bytecode-caller (arg)
  (let ((held (cons arg (vector arg))))
    (list (par-natcall-bytecode-target (vector arg) held)
          (par-natcall-bytecode-target held)
          held)))

(let ((cache (make-temp-file "par-natcall-bytecode-" t))
      (target (byte-compile 'par-natcall-bytecode-target)))
  (unwind-protect
      (progn
        (fset 'par-natcall-bytecode-target target)
        (unless (native-comp-function-p
                 (native-compile 'par-natcall-bytecode-caller
                                 (expand-file-name "caller.eln" cache)))
          (error "Caller did not compile to native code"))
        (dotimes (_ 3)
          (prin1 (par-natcall-bytecode-caller 'x))
          (terpri))
        (fset 'par-natcall-bytecode-rest (byte-compile 'par-natcall-bytecode-rest))
        (defalias 'par-natcall-bytecode-target 'par-natcall-bytecode-rest)
        (prin1 (par-natcall-bytecode-caller 'alias))
        (terpri)
        (fset 'par-natcall-bytecode-target
              (byte-compile '(lambda (first second)
                               (garbage-collect)
                               (list first second))))
        (prin1 (condition-case error-data
                   (par-natcall-bytecode-caller 'arity)
                 (wrong-number-of-arguments
                  (list (car error-data) (nth 2 error-data)))))
        (terpri)
        (fset 'par-natcall-bytecode-target
              (byte-compile '(lambda (first _second)
                               (garbage-collect)
                               (signal 'error (list first)))))
        (prin1 (condition-case error-data
                   (par-natcall-bytecode-caller 'signal)
                 (error error-data)))
        (terpri))
    (fset 'par-natcall-bytecode-target target)
    (delete-directory cache t)))

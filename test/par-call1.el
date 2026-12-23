;;; par-call1.el --- Byte-code argument frame parity -*- lexical-binding: t; -*-

(require 'debug)

(defvar par-call1-state 'global)
(defvar par-call1-debug nil)

(defun par-call1-report (label result)
  (prin1 (list label result))
  (terpri))

(defalias 'par-call1-fixed
  (byte-compile
   '(lambda (a b c)
      (let ((original a))
        (setq a (copy-sequence a))
        (garbage-collect)
        (let ((frame (backtrace-frame 0 'par-call1-fixed)))
          (list (eq (nth 2 frame) original) (eq a original) a b c
                par-call1-state))))))

(defalias 'par-call1-flexible
  (byte-compile '(lambda (a &optional b &rest rest) (list a b rest))))

(defalias 'par-call1-alias 'par-call1-flexible)

(let ((fixed (byte-compile '(lambda (a b c) (par-call1-fixed a b c))))
      (optional (byte-compile '(lambda (a) (par-call1-alias a))))
      (rest (byte-compile '(lambda (a b c d) (par-call1-alias a b c d))))
      (invalid (byte-compile '(lambda (f x) (funcall f x))))
      (definition (symbol-function 'par-call1-flexible)))
  (with-temp-buffer
    (setq-local par-call1-state 'buffer)
    (let ((par-call1-state 'dynamic))
      (par-call1-report 'fixed (funcall fixed (vector "root") 2 3)))
    (par-call1-report 'buffer-local par-call1-state))
  (par-call1-report 'outside par-call1-state)
  (par-call1-report 'optional (funcall optional 1))
  (par-call1-report 'rest (funcall rest 1 2 3 4))
  (par-call1-report 'optional-after-rest (funcall optional 1))
  (advice-add 'par-call1-flexible :filter-return (lambda (x) (cons 'advice x)))
  (par-call1-report 'advice (funcall optional 1))
  (fset 'par-call1-flexible (lambda (x &rest args) (cons 'replacement (cons x args))))
  (par-call1-report 'redefined (funcall rest 1 2 3 4))
  (fset 'par-call1-flexible definition)
  (par-call1-report 'restored (funcall rest 1 2 3 4))
  (par-call1-report 'wrong-arity
                    (condition-case err
                        (funcall invalid 'par-call1-fixed 1)
                      (wrong-number-of-arguments
                       (list (car err)
                             (if (byte-code-function-p (nth 1 err))
                                 'byte-code
                               (nth 1 err))
                             (nth 2 err)))))
  (par-call1-report 'void
                    (condition-case err
                        (funcall invalid 'par-call1-undefined 1)
                      (void-function err)))
  (let ((debugger (lambda (&rest reason) (setq par-call1-debug (car reason)))))
    (unwind-protect
        (progn
          (debug-on-entry 'par-call1-flexible)
          (par-call1-report 'debugger (list (funcall rest 1 2 3 4) par-call1-debug)))
      (cancel-debug-on-entry 'par-call1-flexible))))

(defalias 'par-call1-exit
  (byte-compile
   '(lambda (kind)
      (if (eq kind 'throw)
          (throw 'par-call1-exit 'payload)
        (signal 'wrong-type-argument '(integerp payload))))))

(let ((run (byte-compile
            '(lambda (kind)
               (let ((par-call1-state 'inside))
                 (save-excursion
                   (save-match-data
                     (unwind-protect
                         (progn (goto-char 2)
                                (set-match-data '(1 2))
                                (par-call1-exit kind))
                       (insert "x")))))))))
  (with-temp-buffer
    (insert "abc")
    (goto-char 1)
    (set-match-data '(0 3))
    (par-call1-report 'throw (catch 'par-call1-exit (funcall run 'throw)))
    (par-call1-report 'signal
                      (condition-case err (funcall run 'signal)
                        (wrong-type-argument err)))
    (par-call1-report 'restoration
                      (list (point) (match-data t) (buffer-string) par-call1-state))))

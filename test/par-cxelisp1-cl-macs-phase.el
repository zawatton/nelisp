;;; -*- lexical-binding: t; -*-
(require 'cl-macs)
(require 'macroexp)
(require 'bytecomp)
(defun cxelisp-cl-phase-run (name thunk)
  (condition-case err
      (princ (format "%S %S\n" name (funcall thunk)))
    (error (princ (format "%S (error %S %S)\n" name (car err) (cdr err))))))
(cxelisp-cl-phase-run 'load-time-number (lambda () (cl-load-time-value (+ 1 2))))
(cxelisp-cl-phase-run 'load-time-list (lambda () (cl-load-time-value (list 'a 'b))))
(cxelisp-cl-phase-run 'load-time-read-only (lambda () (cl-load-time-value (+ 4 5) t)))
(cxelisp-cl-phase-run 'load-time-expansion (lambda () (macroexpand-all '(cl-load-time-value (+ 6 7)))))
(cxelisp-cl-phase-run 'eval-when-eval (lambda () (cl-eval-when (eval) (+ 1 2))))
(cxelisp-cl-phase-run 'eval-when-load (lambda () (cl-eval-when (load) (+ 1 2))))
(cxelisp-cl-phase-run 'eval-when-compile (lambda () (cl-eval-when (compile) (+ 2 3))))
(cxelisp-cl-phase-run 'eval-when-execute (lambda () (cl-eval-when (:execute) 8)))
(cxelisp-cl-phase-run 'eval-when-expansion (lambda () (macroexpand-all '(cl-eval-when (eval) (+ 3 4)))))
(let ((compiled (byte-compile (lambda () (cl-load-time-value (+ 10 11))))))
  (cxelisp-cl-phase-run 'compiled-load-time (lambda () (funcall compiled))))

(defun cxelisp-phase-named () (cl-load-time-value (+ 12 13)))
(cxelisp-cl-phase-run 'compiled-named-load-time (lambda () (funcall (byte-compile (symbol-function 'cxelisp-phase-named)))))

(cxelisp-cl-phase-run 'compiled-load-time-outbuffer (lambda () (with-temp-buffer (let ((byte-compile--outbuffer (current-buffer))) (funcall (byte-compile (lambda () (cl-load-time-value (+ 20 22)))))))))

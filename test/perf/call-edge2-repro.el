;;; call-edge2-repro.el --- Trivial Lisp-defined callees -*- lexical-binding: t; -*-

(require 'bytecomp)

(defvar call-edge2-sink nil)

(eval '(defun fxc-setq0 () (setq)) t)
(eval '(defun et0 () nil) t)
(fset 'eb0 (byte-compile '(lambda () nil)))

(when (fboundp 'nelisp--fx-register)
  (nelisp--fx-register 'fxc-setq0)
  (nelisp--fx-register 'et0))

(defconst call-edge2-loops
  (mapcar (lambda (name)
            (cons name (byte-compile
                        `(lambda (n)
                           (dotimes (_ n)
                             (setq call-edge2-sink (,name)))))))
          '(fxc-setq0 et0 eb0)))

(defun call-edge2-run (name iterations)
  "Call NAME from its byte-compiled loop ITERATIONS times.
NAME is one of `fxc-setq0', `et0', or `eb0'."
  (let ((loop (cdr (assq name call-edge2-loops))))
    (unless loop (error "Unknown call-edge fixture %S" name))
    (funcall loop iterations)))

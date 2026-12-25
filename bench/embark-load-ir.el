;;; embark-load-ir.el --- GC-off key binding gate -*- lexical-binding: t; -*-

;; Byte-compile with GNU Emacs 31.1. Load the resulting .elc and invoke
;; embark-load-ir-run with a Callgrind marker provider (pcf-ir-request).
;; Run each EMBARK_IR_ROW with EMBARK_IR_N=0 and with the same positive N
;; for all binaries. Subtract the zero-iteration Ir, then divide by N.

(declare-function pcf-ir-request nil (request))
(defvar text-mode-map)
(defvar embark-load-ir-keys
  (vconcat (mapcar (lambda (c) (kbd (format "C-c %c" c))) "abcdefghijklmnopqrst")))

(defun embark-load-ir-dn (n)
  (dotimes (_ n)
    (let ((m (make-sparse-keymap)))
      (dotimes (i 20) (define-key m (aref embark-load-ir-keys i) 'ignore)))))

(defun embark-load-ir-dp (n)
  (dotimes (_ n)
    (let ((m (make-sparse-keymap)))
      (set-keymap-parent m text-mode-map)
      (dotimes (i 20) (define-key m (aref embark-load-ir-keys i) 'ignore)))))

(defun embark-load-ir-dv (n)
  (let ((m (make-sparse-keymap)) (k (kbd "C-c a")))
    (dotimes (_ n) (define-key m k 'ignore))))

(defun embark-load-ir-ks (n)
  (dotimes (_ n)
    (keymap-set (make-sparse-keymap) "C-c a" 'ignore)))

(defvar embark-load-ir-vector-keys
  (vconcat (mapcar (lambda (c) (vector 3 c)) "abcdefghijklmnopqrst")))

(defun embark-load-ir-vv (n)
  (let ((m (make-sparse-keymap))
        (k [3 ?a]))
    (dotimes (_ n) (define-key m k 'ignore))))

(defun embark-load-ir-vn (n)
  (dotimes (_ n)
    (let ((m (make-sparse-keymap)))
      (dotimes (i 20) (define-key m (aref embark-load-ir-vector-keys i) 'ignore)))))

(defun embark-load-ir-vp (n)
  (dotimes (_ n)
    (let ((m (make-sparse-keymap)))
      (set-keymap-parent m text-mode-map)
      (dotimes (i 20) (define-key m (aref embark-load-ir-vector-keys i) 'ignore)))))

(defun embark-load-ir-run ()
  (require 'text-mode)
  (let ((gc-cons-threshold most-positive-fixnum)
        (f (intern (concat "embark-load-ir-" (getenv "EMBARK_IR_ROW"))))
        (n (string-to-number (getenv "EMBARK_IR_N"))))
    (pcf-ir-request 0)
    (funcall f n)
    (pcf-ir-request 1))
  (princ "DONE\n"))

;;; embark-load-ir.el ends here

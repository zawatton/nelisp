;;; -*- lexical-binding: t -*-
(defvar vmp-v 5)
(defun vmp-f0 () vmp-v)
(let ((print-escape-nonascii t) (print-escape-newlines t) (print-escape-control-characters t) (print-length nil))
  (dolist (spec '((c1 . (lambda (n) (let ((i 0)) (while (< i n) (setq i (1+ i))) i)))
                  (c3 . (lambda (n) (let ((i 0) (l nil)) (while (< i n) (setq l (cons i l)) (setq i (1+ i))) l)))
                  (c2 . (lambda (n) (let ((i 0)) (while (< i n) (vmp-f0) (setq i (1+ i))) i)))))
    (princ (format "(defalias '%s %S)\n" (car spec) (byte-compile (cdr spec))))))
(princ (format "(defvar vmp-v 5)\n(defalias 'vmp-f0 %S)\n" (byte-compile (lambda () vmp-v))))

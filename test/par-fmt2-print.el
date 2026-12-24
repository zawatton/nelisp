;;; par-fmt2-print.el --- Native printer parity -*- lexical-binding: t; -*-

(defun par-fmt2-print-case (label function)
  (let ((text (funcall function)))
    (prin1 (list label text (multibyte-string-p text)))
    (terpri)))

(dolist (object '("alpha" "a\"b\\c" "日本" alpha |foo\ bar| 42 1.25
                  (alpha 42 "beta") [alpha 1.25 ("beta" . -7)]))
  (par-fmt2-print-case 'prin1 (lambda () (prin1-to-string object)))
  (par-fmt2-print-case 'format (lambda () (format "%S" object))))

(par-fmt2-print-case 'print-properties
                     (lambda () (prin1-to-string (list (propertize "x" 'face 'bold)))))
(par-fmt2-print-case 'print-length
                     (lambda () (let ((print-length 1)) (prin1-to-string '(alpha beta)))))
(par-fmt2-print-case 'print-level
                     (lambda () (let ((print-level 1)) (prin1-to-string '((alpha))))))
(par-fmt2-print-case 'print-circle
                     (lambda () (let ((print-circle t) (object (list 'alpha)))
                                  (setcdr object object)
                                  (prin1-to-string object))))
(par-fmt2-print-case 'print-gensym
                     (lambda () (let ((print-gensym t)) (prin1-to-string 'alpha))))
(par-fmt2-print-case 'print-quoted
                     (lambda () (let ((print-quoted nil)) (prin1-to-string '(quote alpha)))))
(par-fmt2-print-case 'escape-newlines
                     (lambda () (let ((print-escape-newlines t)) (prin1-to-string "a\nb"))))
(par-fmt2-print-case 'escape-control
                     (lambda () (let ((print-escape-control-characters t)) (prin1-to-string "a\001b"))))
(par-fmt2-print-case 'escape-multibyte
                     (lambda () (let ((print-escape-multibyte t)) (prin1-to-string "日"))))
(par-fmt2-print-case 'escape-nonascii
                     (lambda () (let ((print-escape-nonascii t)) (prin1-to-string (unibyte-string 255)))))
(par-fmt2-print-case 'float-output-format
                     (lambda () (let ((float-output-format "%.3f")) (prin1-to-string 1.25))))
(par-fmt2-print-case 'print-integers-as-characters
                     (lambda () (let ((print-integers-as-characters t)) (prin1-to-string 268435456))))
(par-fmt2-print-case 'overrides
                     (lambda () (prin1-to-string '(alpha beta) nil '((length . 1)))))
(par-fmt2-print-case 'noescape
                     (lambda () (prin1-to-string "a\"b" t)))
(require 'cl-print)
(par-fmt2-print-case 'cl-printer
                     (lambda () (let ((cl-print-readably t)) (string-as-unibyte (cl-prin1-to-string '(alpha [1 2]))))))
(par-fmt2-print-case 'format-print-length
                     (lambda () (let ((print-length 1)) (format "<<%S>>" '(alpha beta)))))
(par-fmt2-print-case 'format-print-float
                     (lambda () (let ((float-output-format "%.3f")) (format "%S" 1.25))))
(defvaralias 'par-fmt2-print-length 'print-length)
(par-fmt2-print-case 'print-length-alias
                     (lambda () (let ((par-fmt2-print-length 1)) (prin1-to-string '(alpha beta)))))

(defun par-fmt2-print-call (object)
  (prin1-to-string object))

(defun par-fmt2-print-around (original &rest arguments)
  (concat "<" (apply original arguments) ">"))

(par-fmt2-print-case 'advice
                     (lambda ()
                       (let ((byte (byte-compile (symbol-function 'par-fmt2-print-call))))
                         (unwind-protect
                             (progn
                               (advice-add 'prin1-to-string :around #'par-fmt2-print-around)
                               (concat (par-fmt2-print-call 'alpha) (funcall byte "alpha")))
                           (advice-remove 'prin1-to-string #'par-fmt2-print-around)))))
(par-fmt2-print-case 'redefinition
                     (lambda ()
                       (let ((byte (byte-compile (symbol-function 'par-fmt2-print-call)))
                             (original (symbol-function 'prin1-to-string)))
                         (unwind-protect
                             (progn
                               (fset 'prin1-to-string (lambda (&rest _) "redefined"))
                               (concat (par-fmt2-print-call 'alpha) (funcall byte "alpha")))
                           (fset 'prin1-to-string original)))))

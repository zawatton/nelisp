;;; par-defcustom-compiled-default.el --- compiled defcustom defaults are evaluated -*- lexical-binding: t; -*-
;; GNU's byte compiler emits (custom-declare-variable 'X '(funcall #'(lambda () DEFAULT)) ...), passing
;; the default as a quoted expression that custom-declare-variable evaluates.  A Custom fallback that
;; stores DEFAULT unevaluated leaves the option holding the (funcall ...) form, which is non-nil: on
;; 2026-12-02 15 options of the runtime dump did, emacs-redisplay-log-enabled among them, and the GUI
;; then broke on C-x C-c.  GNU 31.1 is the spec; expected output in the .gnu file.
(defun pdcd-row (name form)
  (princ (format "%-26s %S\n" name (condition-case e (funcall form) (error (list 'ERR e))))))
(pdcd-row "quoted funcall default"
          (lambda () (custom-declare-variable 'pdcd-a '(funcall #'(lambda () (+ 1 2))) "A.") pdcd-a))
(pdcd-row "quoted nil default"
          (lambda () (custom-declare-variable 'pdcd-b '(funcall #'(lambda () nil)) "B.") pdcd-b))
(pdcd-row "standard-value expression"
          (lambda () (car (get 'pdcd-a 'standard-value))))
(pdcd-row "defcustom macro"
          (lambda () (eval '(defcustom pdcd-c (* 2 3) "C." :type 'integer) t) pdcd-c))
(pdcd-row "unevaluated options"
          (lambda ()
            (let (bad)
              (mapatoms (lambda (s)
                          (when (and (boundp s) (get s 'standard-value)
                                     (consp (default-value s))
                                     (eq (car (default-value s)) 'funcall)
                                     (equal (default-value s) (car (get s 'standard-value))))
                            (push s bad))))
              (sort bad #'string<))))

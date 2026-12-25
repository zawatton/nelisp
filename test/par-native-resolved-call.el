;;; par-native-resolved-call.el --- Rebind a warmed native call site -*- lexical-binding: t; -*-

;; The caller has a baked corpus row (1031). Its callee is deliberately
;; absent from the baked rows so the caller uses the live function cell.
(defun fxc-undef2 (x) (fxc-nothere2 x))
(defun fxc-nothere2 (x) (+ x 1))
(defun native-resolved-call-target (x) (+ x 30))
(defun native-resolved-call-advice (value) (* 2 value))

(when (fboundp 'nelisp-nc-select)
  (nelisp--fx-register 'fxc-undef2)
  (unless (nelisp-nc-select 'fxc-undef2 'native)
    (error "Missing native caller row"))
  (nelisp--fx-register 'fxc-nothere2))

(defun native-resolved-call-report (phase value)
  (dotimes (_ 8) (fxc-undef2 value))
  (prin1 (list phase (fxc-undef2 value)))
  (terpri))

(native-resolved-call-report 'warm 7)
(fset 'fxc-nothere2 (lambda (x) (+ x 10)))
(native-resolved-call-report 'fset 7)
(advice-add 'fxc-nothere2 :filter-return #'native-resolved-call-advice)
(native-resolved-call-report 'advice 7)
(advice-remove 'fxc-nothere2 #'native-resolved-call-advice)
(native-resolved-call-report 'unadvised 7)

(defalias 'fxc-nothere2 'native-resolved-call-target)
(native-resolved-call-report 'alias 7)
(fset 'native-resolved-call-target (lambda (x) (+ x 40)))
(native-resolved-call-report 'alias-target-fset 7)
(fset 'fxc-nothere2 (symbol-function 'symbol-name))
(native-resolved-call-report 'subr 'probe)
(condition-case data
    (fxc-undef2 7)
  (wrong-type-argument (prin1 data) (terpri)))

(defalias 'fxc-nothere2 'symbol-name)
(native-resolved-call-report 'subr-alias 'probe)
(fmakunbound 'fxc-nothere2)
(condition-case data
    (fxc-undef2 7)
  (void-function (prin1 data) (terpri)))

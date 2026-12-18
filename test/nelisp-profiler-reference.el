;;; nelisp-profiler-reference.el --- Lisp twin of activation classification -*- lexical-binding: t; -*-

(defun nelisp-profiler-reference (operator tier)
  "Return (DISPLAY . TIER) for the classifier in `nl_prof_enter'.
Use public callable operations rather than native object layouts. Accounting
and later engine transitions are unchanged by that classifier."
  (let ((fn operator) (hops 0))
    (while (and (= tier 0) (symbolp fn) fn (< hops 32))
      (setq fn (symbol-function fn) hops (1+ hops)))
    (when (symbolp fn) (setq fn nil))
    (let* ((primitive (and fn (nelisp--lisp-primitive-p fn)))
           (native (and fn (subrp fn) (not primitive)
                        (not (special-form-p fn))))
           (name (cond ((symbolp operator) operator)
                       (primitive (nelisp--lisp-primitive-name fn))
                       ((and (= tier 0) native (not (native-comp-function-p fn)))
                        (intern (subr-name fn))))))
      (cons name (if (and (= tier 0) native) 4 tier)))))

(provide 'nelisp-profiler-reference)

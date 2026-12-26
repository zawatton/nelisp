;;; par-cxman4-shortdoc-helpers.el --- shortdoc helper parity -*- lexical-binding: t; -*-
(require 'shortdoc)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((old shortdoc--groups))
  (unwind-protect
      (progn
        (setq shortdoc--groups nil)
        (shortdoc-add-function 'cxman4 "Examples" '(car :no-eval (car '(x y))))
        (prin1 (list (shortdoc-function-examples 'car)
                     (with-temp-buffer
                       (shortdoc-help-fns-examples-function 'car)
                       (buffer-string))
                     (shortdoc-function-examples 'cxman4-missing)
                     (cxman4-capture-call #'shortdoc-add-function 'cxman4 3 '(car x))
                     (cxman4-capture-call #'shortdoc-function-examples)
                     (cxman4-capture-call #'shortdoc-help-fns-examples-function
                                          'car 'extra)))
        (terpri))
    (setq shortdoc--groups old)))

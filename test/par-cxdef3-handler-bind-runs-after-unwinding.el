;;; -*- lexical-binding: t; -*-
;; handler-bind-runs-after-unwinding
(defmacro cxdef3-row (label form)
  `(princ (format "%s %S\n" ,label
                  (condition-case e ,form (error e)))))
(cxdef3-row "example"
  (eval '(catch 'x
           (handler-bind ((error (lambda (_) (throw 'x (boundp 'v)))))
             (let ((v 1)) (defvar v) (signal 'error nil))))))
(cxdef3-row "neighbor-handler"
  (eval '(catch 'x
           (handler-bind ((error (lambda (_) (throw 'x 'caught))))
             (signal 'error nil)))))
(cxdef3-row "neighbor-condition-case"
  (condition-case e (signal 'error '(cxdef3)) (error (car e))))
(cxdef3-row "error-nonfunction" (funcall 17))

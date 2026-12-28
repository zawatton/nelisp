;;; par-cxman4-command-introspection.el --- Command introspection parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(prin1
 (list
  (list (commandp 'forward-char) (commandp 'ignore)
        (cxman4-capture-call #'commandp 17))
  (list (interactive-form 'forward-char) (interactive-form 'ignore)
        (cxman4-capture-call #'interactive-form 17))
  (list (command-execute 'ignore)
        (cxman4-capture-call #'command-execute nil)
        (cxman4-capture-call #'command-execute))))
(terpri)

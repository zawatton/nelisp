;;; cases.el --- Matched call-path loops -*- lexical-binding: t; -*-

(defmacro callpath-define-case (name arguments operation)
  (let ((active (intern (format "callpath-%s-active" name)))
        (control (intern (format "callpath-%s-control" name))))
    `(progn
       (defun ,active (n expected ,@arguments)
         (ignore expected)
         (let (result)
           (while (> n 0)
             (setq result ,operation
                   n (1- n)))
           result))
       (defun ,control (n expected ,@arguments)
         (ignore ,@arguments)
         (let (result)
           (while (> n 0)
             (setq result expected
                   n (1- n)))
           result)))))

(callpath-define-case symbol-name (symbol) (symbol-name symbol))
(callpath-define-case funcall-car (function cell) (funcall function cell))
(declare-function callpath-get "micro" (symbol property))
(callpath-define-case get (symbol property) (callpath-get symbol property))
(callpath-define-case puthash (key value table) (puthash key value table))
(declare-function callpath-identity "identity" (value))
(callpath-define-case byte-id (value) (callpath-identity value))

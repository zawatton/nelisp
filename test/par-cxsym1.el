;;; par-cxsym1.el --- core symbol definition census sample -*- lexical-binding: t; -*-
(dolist (name '(car cdr cons list list* mapcar mapc mapconcat funcall apply length
                append aref aset eq equal consp atom symbolp numberp stringp
                vectorp error signal message format read eval set setq
                let if when unless defun defmacro))
  (let ((bound (boundp name)))
    (prin1 (list name
                 (fboundp name)
                 (cond ((and (fboundp name) (macrop name)) 'macro)
                       ((and (fboundp name) (special-form-p name)) 'special-form)
                       ((and (fboundp name) (commandp name)) 'command)
                       ((fboundp name) 'function))
                 (and (fboundp name) (func-arity name))
                 bound
                 (and bound (special-variable-p name))))
    (terpri)))

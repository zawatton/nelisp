;;; par-cxman4-smie-config-guess.el --- SMIE guess parity -*- lexical-binding: t; -*-
(require 'smie)
(defun cxman4-capture-call (fn &rest args) (condition-case e (apply fn args) (error (list (car e) (cdr e)))))
(let ((guess (symbol-function 'smie-config--guess)) (msg (symbol-function 'message)) (seen nil))
 (unwind-protect
  (progn
   (fset 'smie-config--guess (lambda (&rest _) nil))
   (fset 'message (lambda (&rest args) (setq seen args)))
   (with-temp-buffer
    (let ((smie-grammar 'unset))
     (let ((edge (cxman4-capture-call #'smie-config-guess)))
      (let ((smie-grammar nil) (smie-config--buffer-local nil))
       (smie-config-guess)
       (prin1 (list edge seen (cxman4-capture-call #'smie-config-guess t)))
       (terpri)))))
  (fset 'smie-config--guess guess) (fset 'message msg)))
)

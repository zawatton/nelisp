;;; par-cxman4-smie-config-set-indent.el --- SMIE indent config parity -*- lexical-binding: t; -*-
(require 'smie)
(defun cxman4-capture-call (fn &rest args) (condition-case e (apply fn args) (error (list (car e) (cdr e)))))
(let ((trace (symbol-function 'smie-config--get-trace)) (guess (symbol-function 'smie-config--guess-value)) (read (symbol-function 'read-string)) (msg (symbol-function 'message)) (messages nil))
 (unwind-protect
  (progn
   (fset 'smie-config--get-trace (lambda () (cons nil (list (list 1 :before "," 2 nil)))))
   (fset 'smie-config--guess-value (lambda (_) 4))
   (fset 'read-string (lambda (&rest _) "5"))
   (fset 'message (lambda (&rest args) (setq messages args)))
   (with-temp-buffer
    (smie-setup nil #'ignore)
    (smie-config-set-indent)
    (let ((normal smie-config--buffer-local))
     (fset 'smie-config--get-trace (lambda () nil))
     (prin1 (list normal (cxman4-capture-call #'smie-config-set-indent) (cxman4-capture-call #'smie-config-set-indent t)))
     (terpri))))
  (fset 'smie-config--get-trace trace) (fset 'smie-config--guess-value guess)
  (fset 'read-string read) (fset 'message msg)))

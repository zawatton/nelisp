key-default 7
key-explicit-nil nil
key-value 9
key-unknown (error error ("Keyword argument :z not one of (:a)"))
key-extra-odd (error error ("Missing argument for :a"))
optional-default (1 4 nil)
optional-nil (1 nil t)
optional-value (1 8 t)
aux (2 5)
key-sup-default (1 5 nil)
key-sup-nil (1 nil t)
key-sup-value (1 6 t)
key-repeated (1 2 t)
compiled-default ((1 4 nil) (1 4 nil))
compiled-nil ((1 nil t) (1 nil t))
compiled-value ((1 8 t) (1 8 t))
macroexpand (defalias 'cxelisp-cl-defun-expansion #'(lambda (x &rest --cl-rest--) "

(fn X &optional (Y 4 Y-P))" (let* ((y-p (and --cl-rest-- t)) (y (if --cl-rest-- (car-safe (prog1 --cl-rest-- (setq --cl-rest-- (cdr --cl-rest--)))) 4))) (progn (if --cl-rest-- (signal 'wrong-number-of-arguments (list 'cxelisp-cl-defun-expansion (+ 2 (length --cl-rest--))))) (progn (list x y y-p))))))

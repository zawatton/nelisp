;;; -*- lexical-binding: t; -*-
;; eval-does-not-bind-macroexp-dynvars
(defmacro cxdef3-row (label form)
  `(princ (format "%s %S\n" ,label
                  (condition-case e ,form (error e)))))
(cxdef3-row "example"
  (let ((macroexp--dynvars nil))
    (eval '(progn (defvar cxdef3-dyn-v)
                  (eval-and-compile
                    (defun cxdef3-dyn-f () (bound-and-true-p cxdef3-dyn-v))
                    (defun cxdef3-dyn-g (x)
                      (let ((cxdef3-dyn-v x)) (cxdef3-dyn-f))))
          (cxdef3-dyn-g 7)) t)))
(cxdef3-row "neighbor-lexical" (eval '(let ((cxdef3-eval-x 3)) cxdef3-eval-x) t))
(cxdef3-row "neighbor-simple" (eval '(+ 2 3) t))
(cxdef3-row "error" (eval '(car 1) t))

;;; par-compile-own-pcase-macro.el --- a file compiles with its own `pcase' macro  -*- lexical-binding: t; -*-
(require 'bytecomp)
(let* ((dir (make-temp-file "par-pcase" t))
       (src (expand-file-name "par-own.el" dir)))
  (write-region (concat ";;; -*- lexical-binding: t; -*-\n"
                        "(pcase-defmacro par-own-pair (a b) (list 'and '(pred consp) (list 'app 'car a) (list 'app 'cdr b)))\n"
                        "(defun par-own-sum (x) (pcase x ((par-own-pair a b) (+ a b))))\n")
                nil src nil 'silent)
  (princ (format "%S\n" (byte-compile-file src)))
  (load (concat src "c") nil t t)
  (princ (format "%S %S\n" (par-own-sum '(2 . 3))
                 (compiled-function-p (symbol-function 'par-own-sum))))
  (delete-directory dir t))
(princ (format "%S\n" (get 'par-own-pair 'pcase-macroexpander)))

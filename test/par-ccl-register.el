;;; par-ccl-register.el --- a compiled CCL program registers  -*- lexical-binding: t; -*-
(require 'ccl)
(define-ccl-program par-ccl-copy '(1 ((loop (read r0) (write r0) (repeat)))))
(princ (format "%S\n" (list (ccl-program-p 'par-ccl-copy)
                            (integerp (get 'par-ccl-copy 'ccl-program-idx)))))
(dolist (program (list nil [0 0 0] [0] ["a" 0 0] 5))
  (princ (format "%S\n" (condition-case err
                            (integerp (register-ccl-program 'par-ccl-other program))
                          (error err)))))

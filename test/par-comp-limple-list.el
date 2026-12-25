;;; par-comp-limple-list.el --- LIMPLE list fast paths -*- lexical-binding: t; -*-

(let* ((directory (make-temp-file "par-comp-limple-list-" t))
       (home (getenv "HOME"))
       (user-emacs-directory (expand-file-name "emacs/" directory))
       (native-comp-eln-load-path (list (expand-file-name "eln" directory)))
       (source (expand-file-name "list-operations.el" directory))
       (output (expand-file-name "list-operations.eln" directory))
       (nelisp (fboundp 'nelisp--native-subr-arity))
       (operations '(car cdr car-safe cdr-safe consp null not)))
  (unwind-protect
      (progn
        (setenv "HOME" (expand-file-name "home" directory))
        (mapc #'make-directory (list (getenv "HOME") user-emacs-directory
                                    (car native-comp-eln-load-path)))
        (when nelisp
          (require 'nelisp-comp)
          (unless (nelisp-comp--initialize-backend)
            (error "NeLisp native compiler probe failed")))
        (with-temp-file source
          (insert ";;; -*- lexical-binding: t; -*-\n")
          (dolist (operation operations)
            (prin1 (list 'defun (intern (format "par-limple-%s" operation))
                         '(object) (list operation 'object))
                   (current-buffer))
            (terpri (current-buffer))))
        (if (and (fboundp 'native-comp-available-p)
                 (or nelisp (native-comp-available-p)))
            (progn (native-compile source output) (native-elisp-load output))
          (byte-compile-file source)
          (load (concat source "c") nil t t))
        (dolist (operation operations)
          (let ((compiled (intern (format "par-limple-%s" operation))))
            (dolist (value (list nil t -42 most-negative-fixnum "text" [a b]
                                 '(nil t -8) (list (cons 'a 'b) '(c) "tail")
                                 (cons 32 -64) (cons 'a 'b)
                                 (cons (make-symbol "x") (vector 'a))))
              (let ((expected (condition-case data (funcall operation value)
                                (error data)))
                    (actual (condition-case data (funcall compiled value)
                              (error data))))
                (garbage-collect)
                (unless (if (memq (car-safe expected) '(wrong-type-argument))
                            (equal actual expected)
                          (eq actual expected))
                  (error "%S %S returned %S, expected %S"
                         compiled value actual expected))))))
        (when nelisp
          (let ((original (symbol-function 'car)))
            (unwind-protect
                (progn
                  (fset 'car (lambda (_object) 'rebound))
                  (unless (eq (par-limple-car '(1 2)) 'rebound)
                    (error "List operation bypassed the rebound primitive")))
              (fset 'car original)))
          (unless (eq (par-limple-car '(1 2)) 1)
            (error "Native list operation ignored the restored definition")))
        (princ "LIMPLE list parity\n"))
    (setenv "HOME" home)
    (delete-directory directory t)))

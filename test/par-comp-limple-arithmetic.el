;;; par-comp-limple-arithmetic.el --- LIMPLE arithmetic fast paths -*- lexical-binding: t; -*-

(let* ((directory (make-temp-file "par-comp-limple-arithmetic-" t))
       (home (getenv "HOME"))
       (user-emacs-directory (expand-file-name "emacs/" directory))
       (native-comp-eln-load-path (list (expand-file-name "eln" directory)))
       (source (expand-file-name "arithmetic.el" directory))
       (output (expand-file-name "arithmetic.eln" directory))
       (nelisp (fboundp 'nelisp--native-subr-arity))
       (upper most-positive-fixnum)
       (lower most-negative-fixnum)
       (arities '((+ . 2) (- . 2) (1+ . 1) (1- . 1)
                  (< . 2) (> . 2) (<= . 2) (>= . 2) (= . 2) (eq . 2))))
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
          (dolist (entry arities)
            (let ((args (if (= (cdr entry) 1) '(a) '(a b))))
              (prin1 (list 'defun (intern (format "par-limple-%s" (car entry)))
                           args (cons (car entry) args))
                     (current-buffer))
              (terpri (current-buffer)))))
        (if (and (fboundp 'native-comp-available-p)
                 (or nelisp (native-comp-available-p)))
            (progn (native-compile source output) (native-elisp-load output))
          (byte-compile-file source)
          (load (concat source "c") nil t t))
        (dolist (entry arities)
          (let* ((primitive (car entry))
                 (native (intern (format "par-limple-%s" primitive)))
                 (symbol (make-symbol "same"))
                 (pairs (list (list 42 -17) (list -18 3) (list -5 -5)
                              (list upper 1) (list lower -1)
                              (list upper -1) (list lower 1)
                              (list upper upper) (list lower upper)
                              (list 3.5 -2) (list symbol symbol)
                              (list 'bad 1))))
            (dolist (pair pairs)
              (let* ((args (if (= (cdr entry) 1) (list (car pair)) pair))
                     (expected (condition-case error-data
                                   (apply primitive args)
                                 (error error-data)))
                     (actual (condition-case error-data
                                 (apply native args)
                               (error error-data))))
                (unless (equal expected actual)
                  (error "%S %S returned %S, expected %S"
                         native args actual expected))))))
        (when nelisp
          (let ((original (symbol-function '+)))
            (unwind-protect
                (progn
                  (fset '+ (lambda (_a _b) 'rebound))
                  (unless (eq (par-limple-+ 1 2) 'rebound)
                    (error "Native arithmetic bypassed a rebound primitive")))
              (fset '+ original)))
          (unless (= (par-limple-+ 1 2) 3)
            (error "Native arithmetic ignored the restored definition")))
        (princ "LIMPLE arithmetic parity\n"))
    (setenv "HOME" home)
    (delete-directory directory t)))

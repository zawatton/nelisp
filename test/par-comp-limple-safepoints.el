;;; par-comp-limple-safepoints.el --- Cached calls and loop polls -*- lexical-binding: t; -*-

(let* ((directory (make-temp-file "par-comp-limple-safepoints-" t))
       (home (getenv "HOME"))
       (user-emacs-directory (expand-file-name "emacs/" directory))
       (native-comp-eln-load-path (list (expand-file-name "eln" directory)))
       (source (expand-file-name "safepoints.el" directory))
       (output (expand-file-name "safepoints.eln" directory))
       (nelisp (fboundp 'nelisp--native-subr-arity))
       (symbols (obarray-make)))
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
          (insert ";;; -*- lexical-binding: t; -*-\n"
                  "(defun par-cached-intern (name table) (intern name table))\n"
                  "(defun par-cached-soft (name table) (intern-soft name table))\n"
                  "(defun par-cached-fold (xs) (let ((sum 0))\n"
                  "  (while xs (setq sum (+ sum (car xs)) xs (cdr xs))) sum))\n"))
        (if (and (fboundp 'native-comp-available-p)
                 (or nelisp (native-comp-available-p)))
            (progn (native-compile source output) (native-elisp-load output))
          (byte-compile-file source)
          (load (concat source "c") nil t t))
        (unless (null (par-cached-soft "cached-name" symbols))
          (error "Fresh obarray contained the test name"))
        (let ((symbol (par-cached-intern (copy-sequence "cached-name") symbols)))
          (garbage-collect)
          (unless (and (eq symbol (par-cached-soft "cached-name" symbols))
                       (eq symbol (par-cached-intern "cached-name" symbols))
                       (equal '(wrong-type-argument stringp 37)
                              (condition-case data (par-cached-intern 37 symbols)
                                (error data))))
            (error "Cached primitive changed an identity or error")))
        (when nelisp
          (let ((original (symbol-function 'intern)))
            (unwind-protect
                (progn
                  (fset 'intern (lambda (_name &optional _table) 'rebound))
                  (unless (eq (par-cached-intern "cached-name" symbols) 'rebound)
                    (error "Cached primitive ignored a rebound function cell")))
              (fset 'intern original))))
        (defvar nelisp-native-poll-force-gc)
        (let ((nelisp-native-poll-force-gc t))
          (unless (= (par-cached-fold '(1 2 3 4)) 10)
            (error "Native loop lost its live slots during a forced GC")))
        (unless (= (par-cached-fold (number-sequence 1 1000)) 500500)
          (error "Quiet native loop returned the wrong result"))
        (princ "LIMPLE safepoint parity\n"))
    (setenv "HOME" home)
    (delete-directory directory t)))

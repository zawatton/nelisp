;;; nelisp-comp-backend-smoke.el --- S11 leaf publication -*- lexical-binding: t; -*-

;; Run with NELISP_COMP_TEST_ELN set to an absolute output path.  NeLisp
;; needs the dynamic reader and an artifact image.

(defun nelisp-comp-smoke-constant ()
  17)

(let ((output (getenv "NELISP_COMP_TEST_ELN")))
  (unless output (error "Set NELISP_COMP_TEST_ELN"))
  (let* ((directory (make-temp-file "nelisp-comp-leaf-" t))
         (home (getenv "HOME"))
         (user-emacs-directory (file-name-as-directory
                                (expand-file-name "emacs" directory)))
         (native-comp-eln-load-path (list (expand-file-name "eln" directory))))
    (unwind-protect
        (progn
          (setenv "HOME" (expand-file-name "home" directory))
          (make-directory (getenv "HOME"))
          (make-directory user-emacs-directory)
          (make-directory (car native-comp-eln-load-path))
          (require 'nelisp-comp)
          (unless (nelisp-comp--initialize-backend)
            (error "NeLisp failed its native compiler capability check"))
          (let ((function (native-compile 'nelisp-comp-smoke-constant output)))
            (unless (and (subrp function)
                         (native-comp-function-p function)
                         (eq function (symbol-function 'nelisp-comp-smoke-constant))
                         (equal (subr-arity function) '(0 . 0))
                         (eql 17 (funcall function)))
              (error "ELN failed native registration or constant execution"))
            (garbage-collect)
            (unless (eql 17 (funcall function))
              (error "Native code disappeared during collection")))
          (princ "S11 native constant passed\n"))
      (setenv "HOME" home)
      (delete-directory directory t))))

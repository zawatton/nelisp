;;; par-source-file-scope.el --- Source eval retains executed declarations -*- lexical-binding: t; -*-

(defun par-source-scope-print (tag value)
  (prin1 (list tag value))
  (terpri))

;; eval must isolate lexical cells while retaining dynamic bindings, with
;; either value of its optional lexical argument.
(par-source-scope-print
 'eval
 (list (eval '(let ((par-source-dynamic 17))
                (list (eval 'par-source-dynamic nil)
                      (eval 'par-source-dynamic t))) nil)
       (eval '(let ((par-source-lexical 23))
                (list (condition-case e (eval 'par-source-lexical nil)
                        (void-variable (car e)))
                      (condition-case e (eval 'par-source-lexical t)
                        (void-variable (car e))))) t)))

(defvar par-source-result nil)
(let ((file (make-temp-file "par-source-scope-" nil ".el")))
  (unwind-protect
      (progn
        (with-temp-file file
          (insert ";;; -*- lexical-binding: t; -*-\n"
                  "(require 'cl-lib)\n"
                  "(with-no-warnings (defvar par-source-local))\n"
                  "(when nil (defvar par-source-skipped))\n"
                  "(defmacro par-source-declare () '(defvar par-source-macro))\n"
                  "(par-source-declare)\n"
                  "(garbage-collect)\n"
                  "(defvar par-source-init (progn (defvar par-source-init-local) nil))\n"
                  "(defun par-source-read ()\n"
                  " (let ((par-source-local 31) (par-source-macro 37)\n"
                  "       (par-source-skipped 41) (par-source-init-local 47))\n"
                  "  (list (eval 'par-source-local nil) (eval 'par-source-local t)\n"
                  "        (eval 'par-source-macro t) (eval 'par-source-init-local t)\n"
                  "        (condition-case e (eval 'par-source-skipped t)\n"
                  "          (void-variable (car e))))))\n"
                  "(setq par-source-result (par-source-read))\n"))
        (load file nil t t)
        (par-source-scope-print 'file par-source-result)
        (par-source-scope-print
         'outside
         (list (special-variable-p 'par-source-local)
               (special-variable-p 'par-source-macro)
               (eval '(let ((par-source-local 43))
                        (condition-case e (eval 'par-source-local t)
                          (void-variable (car e)))) t))))
    (delete-file file)))

;; Exercise the unmodified vendor source even when a fresh .elc is present.
(load "time.el" nil t)
(let ((display-time-string-forms '((format-time-string "%Y" now)))
      (display-time-mail-function (lambda () nil)))
  (display-time-update)
  (par-source-scope-print 'time (and (stringp display-time-string)
                                     (= (length display-time-string) 4))))

;; Keep the interpreter's declaration order across separate source forms.
;; Rebuilding an eval alist must not reverse earlier defvar pushes.
(let ((file (make-temp-file "par-source-order-" nil ".el")))
  (unwind-protect
      (progn
        (with-temp-file file
          (insert ";;; -*- lexical-binding: t; -*-\n"
                  "(defvar par-source-order-a)\n"
                  "(defvar par-source-order-b)\n"
                  "(setq par-source-result (aref (function (lambda () nil)) 2))\n"))
        (load file nil t t)
        (par-source-scope-print
         'order
         (list (eq (car par-source-result) 'par-source-order-b)
               (eq (cadr par-source-result) 'par-source-order-a))))
    (delete-file file)))

;; Differential reference for declaration spine layout: GNU's evaluator
;; preserves adjacent repeats and order when a closure installs its env.
(par-source-scope-print
 'spine
 (eval '(progn
          (defvar par-source-spine-a)
          (defvar par-source-spine-a)
          (defvar par-source-spine-b)
          (let* ((fn (function
                      (lambda ()
                        (let ((par-source-spine-a 59) (par-source-spine-b 61))
                          (list (eval 'par-source-spine-a t)
                                (eval 'par-source-spine-b t))))))
                 (env (aref fn 2)))
            (garbage-collect)
            (list (eq (car env) 'par-source-spine-b)
                  (eq (cadr env) 'par-source-spine-a)
                  (eq (car (cddr env)) 'par-source-spine-a)
                  (funcall fn)))) t))

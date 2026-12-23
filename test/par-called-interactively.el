;;; par-called-interactively.el --- which frames count as interactive -*- lexical-binding: t; -*-

(require 'nadvice)

(defun par-ci-report (tag value) (prin1 (list tag value)) (terpri))

(defun par-ci-inner () (interactive)
  (list (called-interactively-p 'any) (called-interactively-p 'interactive)))
(defun par-ci-outer () (interactive)
  (list (called-interactively-p 'any) (par-ci-inner) (funcall #'par-ci-inner)
        (apply #'par-ci-inner nil) (mapcar (lambda (_) (par-ci-inner)) '(1))))
(defun par-ci-forward () (interactive)
  (list (call-interactively #'par-ci-inner)
        (funcall-interactively #'par-ci-inner)
        (called-interactively-p 'any)))
(defun par-ci-wrapped () (interactive)
  (save-excursion
    (condition-case nil
        (unwind-protect
            (let ((x (when t (called-interactively-p 'any))))
              (dotimes (_ 1) (setq x (list x (called-interactively-p 'any))))
              x)
          nil)
      (error 'failed))))
(defmacro par-ci-macro () '(called-interactively-p 'any))
(defun par-ci-macro-user () (interactive) (par-ci-macro))
(defun par-ci-helper () (called-interactively-p 'any))
(defun par-ci-via-helper () (interactive) (par-ci-helper))

(defun par-ci-all (label)
  (par-ci-report label
                 (list (call-interactively #'par-ci-inner)
                       (funcall-interactively #'par-ci-inner)
                       (par-ci-inner)
                       (funcall #'par-ci-inner)
                       (command-execute #'par-ci-inner)
                       (call-interactively #'par-ci-outer)
                       (par-ci-outer)
                       (call-interactively #'par-ci-forward)
                       (call-interactively #'par-ci-wrapped)
                       (call-interactively #'par-ci-macro-user)
                       (call-interactively #'par-ci-via-helper))))

(par-ci-all 'interpreted-or-loaded)
(dolist (f '(par-ci-inner par-ci-outer par-ci-forward par-ci-wrapped
             par-ci-macro-user par-ci-helper par-ci-via-helper))
  (byte-compile f))
(par-ci-all 'compiled)

;; Lambda commands, interpreted and compiled.
(par-ci-report 'lambda
               (list (call-interactively
                      (lambda () (interactive) (called-interactively-p 'any)))
                     (funcall (lambda () (interactive)
                                (called-interactively-p 'any)))
                     (call-interactively
                      (byte-compile
                       (lambda () (interactive) (called-interactively-p 'any))))) )

;; Advice around a command.
(defun par-ci-advised () (interactive) (list (called-interactively-p 'any)))
(advice-add 'par-ci-advised :before (lambda () (ignore)))
(par-ci-report 'advice-before (list (call-interactively #'par-ci-advised)
                                    (par-ci-advised)))
(advice-add 'par-ci-advised :around (lambda (f &rest a) (apply f a)))
(par-ci-report 'advice-around (list (call-interactively #'par-ci-advised)
                                    (par-ci-advised)))
(defun par-ci-asked () (interactive) 'body)
(advice-add 'par-ci-asked :around
            (lambda (f &rest a)
              (list (apply f a) (called-interactively-p 'any))))
(par-ci-report 'advice-asks (list (call-interactively #'par-ci-asked)
                                  (par-ci-asked)))

;; The keyboard-macro rule: `interactive' excludes macros, `any' does not.
(defvar par-ci-result nil)
(defun par-ci-record () (interactive)
  (setq par-ci-result (list (called-interactively-p 'any)
                            (called-interactively-p 'interactive)
                            (called-interactively-p nil))))
(global-set-key [f5] #'par-ci-record)
(execute-kbd-macro [f5])
(par-ci-report 'kbd-macro par-ci-result)
(call-interactively #'par-ci-record)
(par-ci-report 'call par-ci-result)
(let ((noninteractive nil))
  (call-interactively #'par-ci-record)
  (par-ci-report 'call-tty par-ci-result))

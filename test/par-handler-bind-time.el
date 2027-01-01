;;; par-handler-bind-time.el --- handler-bind runs before unwinding -*- lexical-binding: t; -*-

(require 'cl-lib)
(defvar par-hbt-var 'outer)
(defvar par-hbt-log nil)
(defun par-hbt-note (x) (push x par-hbt-log))
(defmacro par-hbt-run (&rest body)
  `(progn
     (setq par-hbt-log nil)
     (let ((result (condition-case err (catch 'out ,@body)
                     (error (list 'caught (car err))))))
       (prin1 (list result (nreverse par-hbt-log)))
       (terpri))))
(defmacro par-hbt-on-error (&rest body)
  `(handler-bind ((error (lambda (e) (par-hbt-note (list (car e) par-hbt-var)))))
     ,@body))

(par-hbt-run (par-hbt-on-error (let ((par-hbt-var 'inner)) (signal 'error '(1)))))
(par-hbt-run (par-hbt-on-error (condition-case nil (car 1) (error 'inner-wins))))
(par-hbt-run (par-hbt-on-error (condition-case nil (car 1) (arith-error 'no))))
(par-hbt-run
 (handler-bind ((error (lambda (_) (par-hbt-note 'outer))))
   (handler-bind ((error (lambda (_) (par-hbt-note 'first)))
                  (error (lambda (_) (par-hbt-note 'second))))
     (signal 'error nil))))
(par-hbt-run (handler-bind ((error (lambda (_) (throw 'out 'thrown)))) (car 1)))
(par-hbt-run (handler-bind ((error (lambda (_) (signal 'arith-error nil)))) (car 1)))
(par-hbt-run
 (par-hbt-on-error
  (handler-bind ((arith-error (lambda (_) (car 1)))) (/ 1 0))))
(par-hbt-run
 (handler-bind ((error (lambda (_)
                         (handler-bind ((error (lambda (_) (par-hbt-note 'nested))))
                           (condition-case nil (car 1) (error (par-hbt-note 'in-handler)))))))
   (car 1)))
(par-hbt-run (par-hbt-on-error (funcall (byte-compile (lambda () (car 1))))))
(par-hbt-run
 (par-hbt-on-error
  (funcall (byte-compile (lambda () (condition-case nil (car 1) (error 'bc-inner)))))))
(par-hbt-run
 (funcall (byte-compile
           (lambda ()
             (handler-bind ((error (lambda (_) (par-hbt-note 'outer))))
               (catch 'k (condition-case nil (condition-case nil (throw 'k 1) (error 2)) (error 3)))
               (car 1))))))
(par-hbt-run (par-hbt-on-error par-hbt-unbound))
(par-hbt-run (par-hbt-on-error (funcall (lambda (x) x))))
(par-hbt-run (par-hbt-on-error (length 1)))
(par-hbt-run
 (par-hbt-on-error
  (with-temp-buffer (insert "(1 2") (goto-char (point-min))
                    (condition-case nil (read (current-buffer)) (end-of-file 'eof)))))
(par-hbt-run (par-hbt-on-error (read-from-string "(a . b)") 'read-ok))
(par-hbt-run
 (par-hbt-on-error
  (let ((f (make-temp-file "hbt" nil ".el" "(setq par-hbt-var 'loaded)\n")))
    (load f nil t)
    (delete-file f)
    par-hbt-var)))
(par-hbt-run (condition-case nil (car 1) (error 'after)))
;; Internal signals of natives, readers and loaders are as visible as GNU's.
(par-hbt-run (par-hbt-on-error (and (file-attributes "/nonexistent/x") t)))
(par-hbt-run (par-hbt-on-error (require 'par-hbt-no-such-feature nil t)))
(par-hbt-run (par-hbt-on-error (load "/nonexistent/par-hbt" t t)))
(par-hbt-run (par-hbt-on-error (read "(a")))
(par-hbt-run (par-hbt-on-error (read "a)")))
(par-hbt-run (par-hbt-on-error (car (read-from-string "1"))))
(par-hbt-run (par-hbt-on-error (car (read-from-string "foo bar"))))
(par-hbt-run (par-hbt-on-error (eval-after-load 'par-hbt-none (lambda () 1)) 'ok))
(par-hbt-run (par-hbt-on-error (locate-library "par-hbt-no-such-library")))
(par-hbt-run (par-hbt-on-error (event-basic-type 'f1)))
(par-hbt-run (par-hbt-on-error (format-message "a `b'") 'ok))
(par-hbt-run
 (let ((f (make-temp-file "hbt" nil ".el" "(condition-case nil (car 1) (error nil))\n(require 'par-hbt-nf nil t)\n(setq par-hbt-var 'inner-caught)\n")))
   (unwind-protect (par-hbt-on-error (load f nil t) par-hbt-var)
     (delete-file f))))
(par-hbt-run
 (let ((f (make-temp-file "hbt" nil ".el" "(car 1)\n")))
   (unwind-protect (par-hbt-on-error (load f nil t))
     (delete-file f))))
(par-hbt-run

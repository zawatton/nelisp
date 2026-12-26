;;; par-cxelisp1-generator-macro.el --- generator macro parity -*- lexical-binding: t; -*-
(require 'generator)
(require 'macroexp)

(defun cxelisp-normalize-gensyms (form)
  (cond
   ((and (symbolp form)
         (string-match "\\`\\(?:yield-from-\\|iter-do-\\|cps-\\).*?[0-9]+\\'"
                       (symbol-name form)))
    "<gensym>")
   ((consp form)
    (cons (cxelisp-normalize-gensyms (car form))
          (cxelisp-normalize-gensyms (cdr form))))
   ((vectorp form)
    (apply #'vector (mapcar #'cxelisp-normalize-gensyms form)))
   (t form)))

(prin1 (list 'iter-yield-from
             (cxelisp-normalize-gensyms
              (macroexpand-all '(iter-yield-from source)))))
(terpri)
(prin1 (list 'iter-do
             (cxelisp-normalize-gensyms
              (macroexpand-all '(iter-do (x (iter-make (iter-yield 1))) x)))))
(terpri)
(let ((fn (byte-compile
           '(lambda ()
              (iter-do (x (iter-make (iter-yield 2) (iter-yield 3)))
                (+ x 10))))))
  (prin1 (list 'compiled-iter-do (funcall fn)))
  (terpri))

(defun cxelisp-run-yield-from ()
  (let ((got nil))
    (iter-do (x (iter-make
                (iter-yield-from (iter-make (iter-yield 7)))))
      (push x got))
    (nreverse got)))
(prin1 (condition-case err
           (list 'interpreted (cxelisp-run-yield-from))
         (error (list 'interpreted-error (car err) (cadr err)))))
(terpri)
(let ((fn (byte-compile #'cxelisp-run-yield-from)))
  (prin1 (condition-case err
             (list 'byte-compiled (funcall fn))
           (error (list 'byte-compiled-error (car err) (cadr err)))))
  (terpri))

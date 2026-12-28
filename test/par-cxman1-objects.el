;;; par-cxman1-objects-callgrid.el --- objects documented calls -*- lexical-binding: t; -*-
(defun cxm1-capture (name label form)
  (let ((out (generate-new-buffer " *cxm1-out*")) value err)
    (unwind-protect
        (progn
          (condition-case e
              (let ((standard-output out) (gensym-counter 0)) (setq value (eval form)))
            (error (setq err e)))
          (string-to-list
           (replace-regexp-in-string
            "0x[[:xdigit:]]+" "0xADDR"
            (replace-regexp-in-string
             (regexp-quote (system-name)) "HOST"
             (replace-regexp-in-string
              (regexp-quote (user-login-name)) "USER"
              (prin1-to-string
               (list name label (if err 'error 'ok)
                     (and err (car err)) (and err (prin1-to-string (let ((d (cdr err))) (if (and (eq (car err) (quote wrong-number-of-arguments)) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))
                     value (with-current-buffer out (buffer-string))))
              t t) t t) t t)))
      (kill-buffer out))))
(prin1 (cxm1-capture 'make-finalizer 'normal '(eq (type-of (make-finalizer #'identity)) 'finalizer))) (terpri)
(prin1 (cxm1-capture 'make-finalizer 'edge '(eq (type-of (make-finalizer #'ignore)) 'finalizer))) (terpri)
(prin1 (cxm1-capture 'make-finalizer 'wrong '(make-finalizer))) (terpri)
(prin1 (cxm1-capture 'type-of 'normal '(type-of nil))) (terpri)
(prin1 (cxm1-capture 'type-of 'edge '(type-of nil))) (terpri)
(prin1 (cxm1-capture 'type-of 'wrong '(type-of))) (terpri)
(prin1 (cxm1-capture 'cl-type-of 'normal '(cl-type-of nil))) (terpri)
(prin1 (cxm1-capture 'cl-type-of 'edge '(cl-type-of nil))) (terpri)
(prin1 (cxm1-capture 'cl-type-of 'wrong '(cl-type-of))) (terpri)
(prin1 (cxm1-capture 'eq 'normal '(eq 1 1))) (terpri)
(prin1 (cxm1-capture 'eq 'edge '(eq nil nil))) (terpri)
(prin1 (cxm1-capture 'eq 'wrong '(eq))) (terpri)
(prin1 (cxm1-capture 'equal 'normal '(equal 1 1))) (terpri)
(prin1 (cxm1-capture 'equal 'edge '(equal nil nil))) (terpri)
(prin1 (cxm1-capture 'equal 'wrong '(equal))) (terpri)
(prin1 (cxm1-capture 'equal-including-properties 'normal '(equal-including-properties 1 1))) (terpri)
(prin1 (cxm1-capture 'equal-including-properties 'edge '(equal-including-properties nil nil))) (terpri)
(prin1 (cxm1-capture 'equal-including-properties 'wrong '(equal-including-properties))) (terpri)

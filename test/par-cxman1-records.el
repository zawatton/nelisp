;;; par-cxman1-records-callgrid.el --- records documented calls -*- lexical-binding: t; -*-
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
(prin1 (cxm1-capture 'recordp 'normal '(recordp nil))) (terpri)
(prin1 (cxm1-capture 'recordp 'edge '(recordp nil))) (terpri)
(prin1 (cxm1-capture 'recordp 'wrong '(recordp))) (terpri)
(prin1 (cxm1-capture 'record 'normal '(record 'cxm1 2))) (terpri)
(prin1 (cxm1-capture 'record 'edge '(record 'cxm1 0))) (terpri)
(prin1 (cxm1-capture 'record 'wrong '(record))) (terpri)
(prin1 (cxm1-capture 'make-record 'normal '(make-record 'cxm1 2))) (terpri)
(prin1 (cxm1-capture 'make-record 'edge '(make-record 'cxm1 0))) (terpri)
(prin1 (cxm1-capture 'make-record 'wrong '(make-record))) (terpri)
(prin1 (cxm1-capture 'cl-old-struct-compat-mode 'normal '(cl-old-struct-compat-mode nil))) (terpri)
(prin1 (cxm1-capture 'cl-old-struct-compat-mode 'edge '(cl-old-struct-compat-mode nil))) (terpri)
(prin1 (cxm1-capture 'cl-old-struct-compat-mode 'wrong '(cl-old-struct-compat-mode))) (terpri)

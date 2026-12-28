;;; par-cxman4-set-auto-mode.el --- Auto mode selection parity -*- lexical-binding: t; -*-

(prin1 (with-temp-buffer
         (let ((buffer-file-name "cxman4.foo")
               (auto-mode-alist '(("\\.foo\\'" . text-mode)))
               (inhibit-local-variables t))
           (set-auto-mode)
           major-mode)))
(terpri)
(prin1 (with-temp-buffer
         (let ((buffer-file-name nil))
           (set-auto-mode)
           major-mode)))
(terpri)
(prin1 (condition-case err (set-auto-mode nil nil)
         (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(terpri)

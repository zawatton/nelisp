;;; par-cxman4-call-shell-region.el --- Shell region parity -*- lexical-binding: t; -*-

(prin1 (with-temp-buffer
         (insert "cxman4")
         (let ((status (call-shell-region (point-min) (point-max)
                                          "cat" nil nil)))
           (list status (buffer-string)))))
(terpri)
(prin1 (with-temp-buffer
         (list (call-shell-region (point-min) (point-max) "cat" nil nil)
               (buffer-string))))
(terpri)
(prin1 (condition-case err (call-shell-region)
         (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(terpri)

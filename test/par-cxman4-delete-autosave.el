;;; par-cxman4-delete-autosave.el --- Auto save deletion parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(prin1
 (let ((root (make-temp-file "cxman4-delete-auto-" t)))
   (unwind-protect
       (with-temp-buffer
         (let ((buffer-file-name (expand-file-name "real" root))
               (buffer-auto-save-file-name (expand-file-name "auto" root)))
           (with-temp-file buffer-auto-save-file-name (insert "auto"))
           (let ((delete-auto-save-files t))
             (delete-auto-save-file-if-necessary t))
           (let ((deleted (not (file-exists-p buffer-auto-save-file-name))))
             (with-temp-file buffer-auto-save-file-name (insert "auto"))
             (let ((delete-auto-save-files nil))
               (delete-auto-save-file-if-necessary t))
             (list deleted (file-exists-p buffer-auto-save-file-name)
                   (cxman4-capture-call #'delete-auto-save-file-if-necessary t t)))))
     (delete-directory root t))))
(terpri)

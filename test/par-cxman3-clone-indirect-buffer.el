;;; -*- lexical-binding: t; -*-
(defun cxman3-clone-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(with-temp-buffer
  (rename-buffer "*cxman3-clone-base*")
  (insert "abc")
  (let ((clone (clone-indirect-buffer "*cxman3-clone-copy*" nil)))
    (unwind-protect
        (prin1 (list (buffer-name clone)
                     (buffer-name (buffer-base-buffer clone))
                     (with-current-buffer clone (buffer-string))))
      (kill-buffer clone))))
(terpri)
(with-temp-buffer
  (rename-buffer "*cxman3-clone-edge*")
  (let ((clone (clone-indirect-buffer nil nil t)))
    (unwind-protect
        (prin1 (list (buffer-name clone)
                     (buffer-name (buffer-base-buffer clone))))
      (kill-buffer clone))))
(terpri)
(prin1 (cxman3-clone-capture (lambda () (clone-indirect-buffer nil nil nil t))))
(terpri)

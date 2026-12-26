;; -*- lexical-binding: t; -*-
(defun cxman3-blank-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(with-temp-buffer
  (insert "one\n\n\n\ntwo\n")
  (goto-char 6)
  (let ((middle (list (delete-blank-lines) (buffer-string) (point))))
    (erase-buffer)
    (insert "one\n\ntwo")
    (goto-char 2)
    (let ((nonblank (list (delete-blank-lines) (buffer-string))))
      (erase-buffer)
      (insert "one\n\n")
      (goto-char (point-max))
      (let ((edge (list (delete-blank-lines) (buffer-string))))
        (prin1 (list middle nonblank edge
                     (cxman3-blank-probe (lambda () (delete-blank-lines 1)))))
        (terpri)))))

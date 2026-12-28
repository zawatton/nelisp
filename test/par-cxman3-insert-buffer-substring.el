;; -*- lexical-binding: t; -*-
(defun cxman3-insert-buffer-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(let ((source (get-buffer-create "*cxman3-source*")))
  (with-current-buffer source
    (erase-buffer)
    (insert "aλbc")
    (put-text-property 2 3 'face 'bold))
  (with-temp-buffer
    (insert "X")
    (insert-buffer-substring source 2 4)
    (prin1 (list (buffer-string)
                 (text-properties-at 2)
                 (cxman3-insert-buffer-capture
                  (lambda () (insert-buffer-substring 7)))
                 (cxman3-insert-buffer-capture
                  (lambda () (insert-buffer-substring source 3 2)))))
    (terpri))
  (with-temp-buffer
    (insert-buffer-substring-no-properties source 2 4)
    (prin1 (list (buffer-string) (text-properties-at 1)
                 (cxman3-insert-buffer-capture
                  (lambda () (insert-buffer-substring-no-properties 7)))
                 (cxman3-insert-buffer-capture
                  (lambda () (insert-buffer-substring-no-properties)))))
    (terpri))
  (kill-buffer source))

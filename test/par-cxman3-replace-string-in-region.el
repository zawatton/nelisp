;;; -*- lexical-binding: t; -*-
(defun cxman3-replstr-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err))))))
(prin1 (with-temp-buffer
         (insert "cat Cat cat")
         (goto-char (point-min))
         (let ((count (replace-string-in-region "cat" "dog")))
           (list count (buffer-string)))))
(terpri)
(prin1 (with-temp-buffer
         (insert "abc")
         (list (replace-string-in-region "z" "x") (buffer-string))))
(terpri)
(prin1 (cxman3-replstr-capture (lambda () (replace-string-in-region "a" "b" nil nil t))))
(terpri)

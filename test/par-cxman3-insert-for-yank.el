;;; -*- lexical-binding: t; -*-
(defun cxman3-ifyank-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (cdr err)))))
(prin1 (with-temp-buffer (list (insert-for-yank "plain") (buffer-string))))
(terpri)
(prin1 (with-temp-buffer
         (let ((yank-transform-functions (list (lambda (s) (concat "<" s ">")))))
           (list (insert-for-yank "x") (buffer-string)))))
(terpri)
(prin1 (cxman3-ifyank-capture (lambda () (insert-for-yank 12))))
(terpri)

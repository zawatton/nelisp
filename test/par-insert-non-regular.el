;;; par-insert-non-regular.el --- inserting a device -*- lexical-binding: t -*-

;;; Code:

(dolist (form '((insert-file-contents "/dev/urandom" nil 5 10)
                (progn (insert-file-contents "/dev/urandom" nil nil 10) (buffer-size))
                (insert-file-contents "/dev/urandom" t nil 10)
                (insert-file-contents "/dev/urandom" nil nil 10 t)
                (insert-file-contents "/dev/null")
                (insert-file-contents "/dev/urandom" nil 0 3)
                (progn (insert-file-contents-literally "/dev/zero" nil nil 4)
                       (buffer-string))))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (prin1 (condition-case error (eval form t) (error error)))
    (terpri)))

;;; par-insert-non-regular.el ends here

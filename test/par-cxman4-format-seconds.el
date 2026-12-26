;;; par-cxman4-format-seconds.el --- Duration formatting parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../lisp/nelisp-stdlib-misc.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun nelisp-stdlib-format-seconds ")
      (backward-char (length "(defun nelisp-stdlib-format-seconds "))
      (dotimes (_ 2) (eval (read (current-buffer)))))))
(unless (fboundp 'nelisp--syscall-path-int) (require 'time-date))
(dolist (case '(("%h:%m:%s" 3661)
                ("%y%z%d%h%m%s" 0)
                ("%h:%m:%s" -61)
                ("λ %s" 3)))
  (prin1 (apply #'format-seconds case))
  (terpri))
(prin1 (condition-case err (format-seconds "%s")
         (error (list (car err) (cdr err)))))
(terpri)
(prin1 (condition-case err (format-seconds "%s" 1 "extra")
         (error (list (car err) (cdr err)))))
(terpri)

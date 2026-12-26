;;; par-cxman4-event-position.el --- Event position parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-keymap-builtins.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun event-start (&rest arguments)")
      (backward-char (length "(defun event-start (&rest arguments)"))
      (dotimes (_ 2) (eval (read (current-buffer)))))))
(dolist (case (list (list #'event-start '(mouse-1 start end))
                    (list #'event-start '(mouse-1 only-position))
                    (list #'event-start '(touchscreen-begin (device window (10 . 20) 7)))
                    (list #'event-end '(mouse-1 start end))
                    (list #'event-end '(mouse-1 only-position))
                    (list #'event-end '(touchscreen-end (device window (20 . 30) 8)))))
  (prin1 (funcall (car case) (cadr case)))
  (terpri))
(dolist (function (list #'event-start #'event-end))
  (dolist (arguments '(nil (mouse-1 start end extra)))
    (prin1 (condition-case err (apply function arguments)
             (error (list (car err) (cdr err)))))
    (terpri)))

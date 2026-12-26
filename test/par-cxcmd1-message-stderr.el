;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (let ((file (expand-file-name "../lisp/nelisp-stdlib-misc.el"
                                (file-name-directory load-file-name)))
        (form nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (while (and (not form) (< (point) (point-max)))
        (let ((candidate (read (current-buffer))))
          (when (and (eq (car-safe candidate) 'defun)
                     (eq (cadr candidate) 'message))
            (setq form candidate)))))
    (unless form
      (error "message definition not found"))
    (fmakunbound 'message)
    (eval form t)))
(message "message stream probe")

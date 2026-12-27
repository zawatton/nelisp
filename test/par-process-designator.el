;;; par-process-designator.el --- Process designators of public functions -*- lexical-binding: t; -*-

(defun par-process-designator--try (form)
  (condition-case err
      (let ((value (eval form t)))
        (if (processp value) 'proc value))
    (error (cons (car err)
                 (if (stringp (cadr err))
                     (list (cadr err))
                   (mapcar (lambda (x) (if (bufferp x) 'buffer x)) (cdr err)))))))

(defvar par-process-designator--p nil)
(setq par-process-designator--p
      (make-process :name "par-cat" :command (list "cat") :connection-type 'pipe
                    :noquery t :buffer (get-buffer-create " par-cat")))
(unwind-protect
    (dolist (form '((process-status par-process-designator--p)
                    (process-status "par-cat")
                    (process-status "par-none")
                    (process-status (get-buffer " par-cat"))
                    (process-status nil)
                    (process-status 5)
                    (processp "par-cat")
                    (process-send-string par-process-designator--p 5)
                    (process-send-string par-process-designator--p "a")
                    (process-send-string "par-cat" "a")
                    (process-send-string (get-buffer " par-cat") "a")
                    (process-send-string "par-none" "a")
                    (process-send-string 5 "a")
                    (delete-process "par-none")
                    (progn (delete-process par-process-designator--p)
                           (process-status par-process-designator--p))))
      (prin1 (list form (par-process-designator--try form)))
      (terpri))
  (delete-process par-process-designator--p))

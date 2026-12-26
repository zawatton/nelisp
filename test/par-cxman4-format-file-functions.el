;;; par-cxman4-format-file-functions.el --- format file operations parity -*- lexical-binding: t; -*-
(require 'format)
(defun cxman4-capture-call (fn &rest args) (condition-case e (apply fn args) (error (list (car e) (cdr e)))))
(let* ((dir (make-temp-file "cxman4-fmt-" t))
       (input (expand-file-name "in.txt" dir))
       (empty (expand-file-name "empty.txt" dir))
       (output (expand-file-name "out.txt" dir)))
 (unwind-protect
  (progn
   (with-temp-file input (insert "abc"))
   (with-temp-file empty)
   (with-temp-buffer
    (let ((a (format-insert-file input nil)) (b (format-insert-file empty nil)))
     (prin1 (list (list (buffer-string) (cadr a)) (list (buffer-string) (cadr b))
                  (cxman4-capture-call #'format-insert-file)
                  (cxman4-capture-call #'format-insert-file input nil 0 1 2))))
    (terpri))
   (let ((f (format-find-file input nil)))
    (prin1 (list (bufferp f) (buffer-live-p f) (cxman4-capture-call #'format-find-file input)))
    (terpri)
    (when (buffer-live-p f) (kill-buffer f)))
   (with-temp-buffer
    (insert "out")
    (prin1 (list (format-write-file output nil) (file-exists-p output)
                 (cxman4-capture-call #'format-write-file output nil nil nil)))
    (terpri)))
  (delete-directory dir t)))

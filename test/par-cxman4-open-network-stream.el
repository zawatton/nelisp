;;; par-cxman4-open-network-stream.el --- network stream forwarding parity -*- lexical-binding: t; -*-
(require 'network-stream)
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/nelisp-process-adapter/src/nelisp-process-adapter.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defvar nelisp-process-adapter--original-open-network-stream")
      (backward-char
       (length "(defvar nelisp-process-adapter--original-open-network-stream"))
      (eval (read (current-buffer)) t)
      (search-forward "(defun open-network-stream (&rest arguments)")
      (backward-char (length "(defun open-network-stream (&rest arguments)"))
      (eval (read (current-buffer)) t))))
(defun cxman4-network-capture (&rest args)
  (condition-case err (apply #'open-network-stream args)
    (error (list (car err) (cdr err)))))
(let ((original (symbol-function 'make-network-process)))
  (unwind-protect
      (progn
        (fset 'make-network-process (lambda (&rest args) (cons 'network args)))
        (prin1 (list (open-network-stream "n" nil "host" 42 :type 'plain)
                     (open-network-stream "e" nil "" 0 :nowait t)
                     (cxman4-network-capture "n" nil "host")
                     (cxman4-network-capture "n" nil 7 42 :type 'plain)))
        (terpri))
    (fset 'make-network-process original)))

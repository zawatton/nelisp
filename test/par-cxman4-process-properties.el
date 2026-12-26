;;; par-cxman4-process-properties.el --- Process property parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp-process-buffer-p))
    (let ((source-file (expand-file-name "../lisp/nelisp-process-buffer.el"
                                         (file-name-directory test-file))))
      (with-temp-buffer
        (insert-file-contents source-file)
        (goto-char (point-min))
        (search-forward "(defun nelisp-process-buffer-get ")
        (backward-char (length "(defun nelisp-process-buffer-get "))
        (eval (read (current-buffer)))
        (search-forward "(defun nelisp-process-buffer-put ")
        (backward-char (length "(defun nelisp-process-buffer-put "))
        (eval (read (current-buffer)))))))
(prin1
 (let ((process (start-process "cxman4-properties" nil "/bin/cat")))
   (unwind-protect
       (list (list (process-put process :cxman4 "value")
                   (process-put process :cxman4 nil)
                   (cxman4-capture-call #'process-put 17 :cxman4 "bad"))
             (list (process-get process :cxman4)
                   (process-get process :missing)
                   (cxman4-capture-call #'process-get 17 :cxman4)))
     (delete-process process))))
(terpri)

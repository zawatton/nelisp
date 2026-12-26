;;; par-cxman4-process-send-region-parity.el --- Send buffer regions to processes -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-process-events.el"
                         (file-name-directory test-file)))
      (search-forward "(defun process-send-region (&rest arguments)")
      (backward-char (length "(defun process-send-region (&rest arguments)"))
      (eval (read (current-buffer))))))

(defun cxman4-with-send-process (input function)
  (let* ((buffer (generate-new-buffer "cxman4-send"))
         (process (start-process "cxman4-send" buffer "/bin/cat")))
    (unwind-protect
        (with-temp-buffer
          (insert input)
          (funcall function process))
      (when (process-live-p process) (delete-process process))
      (kill-buffer buffer))))

(prin1 (cxman4-with-send-process
        "abc"
        (lambda (process)
          (let ((start (copy-marker (point-min)))
                (end (copy-marker (point-max))))
            (process-send-region process start end)))))
(terpri)
(prin1 (cxman4-with-send-process
        ""
        (lambda (process)
          (process-send-region process (point-min) (point-max)))))
(terpri)
(prin1 (condition-case err (process-send-region)
         (error (list (car err) (cdr err)))))
(terpri)

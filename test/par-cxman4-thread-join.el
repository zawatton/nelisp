;;; par-cxman4-thread-join.el --- Thread creation and join parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-thread-1.el" (file-name-directory test-file)))
      (dolist (definition '("(defvar emacs-cc-thread-1--threads" "(defun make-thread (&rest arguments)"))
        (goto-char (point-min))
        (search-forward definition)
        (backward-char (length definition))
        (eval (read (current-buffer)))))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-thread-2.el" (file-name-directory test-file)))
      (dolist (definition '("(defun emacs-cc-thread-2--check-thread" "(defun thread-live-p" "(defun thread-name"))
        (goto-char (point-min))
        (search-forward definition)
        (backward-char (length definition))
        (eval (read (current-buffer)))))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-census-process-w302.el" (file-name-directory test-file)))
      (search-forward "(defun thread-join (&rest arguments)")
      (backward-char (length "(defun thread-join (&rest arguments)"))
      (eval (read (current-buffer))))))



(prin1 (let ((thread (make-thread (lambda () 42) "cxman4-worker")))
         (list (threadp thread) (thread-name thread) (thread-join thread)
               (thread-live-p thread))))
(terpri)
(prin1 (let ((thread (make-thread (lambda () nil))))
         (list (threadp thread) (thread-name thread) (thread-join thread))))
(terpri)
(prin1 (list (condition-case err (make-thread)
               (error (list (car err) (cdr err))))
             (condition-case err (make-thread (lambda () nil) nil nil nil)
               (error (list (car err) (cdr err))))
             (condition-case err (thread-join)
               (error (list (car err) (cdr err))))))
(terpri)

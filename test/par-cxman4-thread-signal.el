;;; par-cxman4-thread-signal.el --- Thread signal parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-thread-2.el" (file-name-directory test-file)))
      (dolist (definition '("(defun emacs-cc-thread-2--check-thread" "(defun thread-signal (&rest arguments)"))
        (goto-char (point-min))
        (search-forward definition)
        (backward-char (length definition))
        (eval (read (current-buffer)))))))



(prin1 (list (thread--blocker (current-thread))
             (condition-case err
                 (thread-signal (current-thread) 'error '(cxman4-signal))
               (error (list (car err) (cdr err))))))
(terpri)
(prin1 (list (condition-case err (thread-signal)
               (error (list (car err) (cdr err))))
             (condition-case err (thread-signal (current-thread) 'error nil nil)
               (error (list (car err) (cdr err))))
             (condition-case err (thread--blocker nil)
               (error (list (car err) (cdr err))))))
(terpri)

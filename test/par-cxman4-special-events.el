;;; par-cxman4-special-events.el --- special event parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((test-file (or load-file-name buffer-file-name)))
  (when (or (symbol-file 'insert-special-event 'defun)
            (not (fboundp 'insert-special-event)))
    (when (fboundp 'insert-special-event) (fmakunbound 'insert-special-event))
    (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-input-state-1.el"
                                 (file-name-directory test-file)))
    (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                                 (file-name-directory test-file)))
    (when (fboundp 'emacs-command-loop--read-event-raw)
      (fmakunbound 'emacs-command-loop--read-event-raw))
    (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                                 (file-name-directory test-file)))))
(prin1 (list (insert-special-event '(sleep-event pre-sleep))
             (insert-special-event '(focus-in))
             (cxman4-capture-call #'insert-special-event 'sleep-event)))
(terpri)

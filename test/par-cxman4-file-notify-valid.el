;;; par-cxman4-file-notify-valid.el --- file watch validity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(require 'filenotify)
(let ((test-file (or load-file-name buffer-file-name)))
  (when (null file-notify--library)
    (when (fboundp 'file-name-unquote) (fmakunbound 'file-name-unquote))
    (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-fileio-builtins.el"
                                 (file-name-directory test-file)))
    (when (fboundp 'inotify-add-watch) (fmakunbound 'inotify-add-watch))
    (when (fboundp 'inotify-rm-watch) (fmakunbound 'inotify-rm-watch))
    (when (fboundp 'inotify-valid-p) (fmakunbound 'inotify-valid-p))
    (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-inotify-1.el"
                                 (file-name-directory test-file)))
    (when (fboundp 'insert-special-event) (fmakunbound 'insert-special-event))
    (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-input-state-1.el"
                                 (file-name-directory test-file)))
    (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                                 (file-name-directory test-file)))
    (when (fboundp 'emacs-command-loop--read-event-raw)
      (fmakunbound 'emacs-command-loop--read-event-raw))
    (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                                 (file-name-directory test-file)))))
(let* ((dir (make-temp-file "cxman4-watch-" t))
       (watch (file-notify-add-watch dir '(change) #'ignore)))
  (unwind-protect
      (prin1 (list (file-notify-valid-p watch)
                   (file-notify-valid-p nil)
                   (cxman4-capture-call #'file-notify-valid-p 17)
                   (progn (file-notify-rm-watch watch)
                          (file-notify-valid-p watch))))
    (delete-directory dir t)))
(terpri)

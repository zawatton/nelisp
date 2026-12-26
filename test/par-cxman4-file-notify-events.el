;;; par-cxman4-file-notify-events.el --- filesystem event parity -*- lexical-binding: t; -*-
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
                                 (file-name-directory test-file))))
)
(let* ((dir (make-temp-file "cxman4-events-" t))
       (target (expand-file-name "target" dir))
       (new-target (expand-file-name "new-target" dir))
       (seen nil)
       watch)
  (unwind-protect
      (progn
        (write-region "before" nil target nil 'silent)
        (setq watch
              (file-notify-add-watch
               dir '(change)
               (lambda (event)
                 (when (or (equal (nth 2 event) target)
                           (equal (nth 2 event) new-target))
                   (push (list (file-name-nondirectory (nth 2 event))
                               (nth 1 event)) seen)))))
        (write-region "after" nil target nil 'silent)
        (dotimes (_ 12) (read-event nil nil 0.03))
        (write-region "created" nil new-target nil 'silent)
        (dotimes (_ 12) (read-event nil nil 0.03))
        (prin1 (delete-dups (nreverse seen))))
    (when watch (file-notify-rm-watch watch))
    (delete-directory dir t)))
(terpri)

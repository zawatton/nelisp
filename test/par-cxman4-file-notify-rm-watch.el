;;; par-cxman4-file-notify-rm-watch.el --- remove a watch -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(require 'filenotify)
(let ((test-file (or load-file-name buffer-file-name)))
  (when (symbol-file 'insert-special-event 'defun)
    (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-inotify-1.el"
                                 (file-name-directory test-file)))
    (fmakunbound 'insert-special-event)
    (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-input-state-1.el"
                                 (file-name-directory test-file)))))
(let* ((dir (make-temp-file "cxman4-watch-" t))
       (watch (file-notify-add-watch dir '(change) #'ignore)))
  (unwind-protect
      (prin1 (list (list (file-notify-valid-p watch)
                         (progn (file-notify-rm-watch watch)
                                (file-notify-valid-p watch)))
                   (file-notify-rm-watch nil)
                   (cxman4-capture-call #'file-notify-rm-watch watch nil)))
    (file-notify-rm-watch watch)
    (delete-directory dir t)))
(terpri)

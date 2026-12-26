;;; par-cxman4-file-notify-rm-all.el --- remove all watches -*- lexical-binding: t; -*-
(require 'filenotify)
(let ((test-file (or load-file-name buffer-file-name)))
  (when (symbol-file 'insert-special-event 'defun)
    (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-inotify-1.el"
                                 (file-name-directory test-file)))
    (fmakunbound 'insert-special-event)
    (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-input-state-1.el"
                                 (file-name-directory test-file)))))
(let* ((dir-a (make-temp-file "cxman4-watch-a-" t))
       (dir-b (make-temp-file "cxman4-watch-b-" t))
       (watch-a (file-notify-add-watch dir-a '(change) #'ignore))
       (watch-b (file-notify-add-watch dir-b '(change) #'ignore)))
  (unwind-protect
      (prin1 (list (and (file-notify-valid-p watch-a)
                        (file-notify-valid-p watch-b))
                   (progn (file-notify-rm-all-watches)
                          (and (not (file-notify-valid-p watch-a))
                               (not (file-notify-valid-p watch-b))))
                   (progn (file-notify-rm-all-watches) t)))
    (delete-directory dir-a t)
    (delete-directory dir-b t)))
(terpri)

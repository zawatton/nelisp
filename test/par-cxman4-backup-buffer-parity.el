;;; par-cxman4-backup-buffer-parity.el --- Backup buffer behavior -*- lexical-binding: t; -*-
(require 'files)
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-fileio-builtins.el"
                         (file-name-directory test-file)))
      (search-forward "(defun copy-file (file newname &optional")
      (backward-char (length "(defun copy-file (file newname &optional"))
      (eval (read (current-buffer))))))


(prin1 (let* ((file (make-temp-file "cxman4-backup"))
              (backup (make-backup-file-name file))
              (make-backup-files t)
              (backup-inhibited nil)
              (backup-by-copying t))
         (unwind-protect
             (progn
               (with-temp-buffer (insert "disk") (write-region (point-min) (point-max) file nil 'silent))
               (with-temp-buffer
                 (setq buffer-file-name file)
                 (insert "unsaved")
                 (backup-buffer)
                 (list buffer-backed-up (file-exists-p backup))))
           (when (file-exists-p backup) (delete-file backup))
           (when (file-exists-p file) (delete-file file)))))
(terpri)
(prin1 (with-temp-buffer
         (setq buffer-file-name nil)
         (backup-buffer)))
(terpri)
(prin1 (condition-case err (backup-buffer 17)
         (error (list (car err) (cdr err)))))
(terpri)

;;; par-dired-first-change.el --- Dired readin modification hook parity -*- lexical-binding: t; -*-

(require 'dired)
(require 'dired-aux)

(let ((directory (make-temp-file "par-dired-first-change-" t))
      (dired-listing-switches "-alh")
      (dired-use-ls-dired t)
      (coding-system-for-read 'utf-8-unix)
      observations buffer)
  (unwind-protect
      (let ((first-change-hook
             (list (lambda ()
                     (when (derived-mode-p 'dired-mode)
                       (push (list (buffer-modified-p)
                                   inhibit-modification-hooks
                                   (= (buffer-size) 0))
                             observations))))))
        (write-region "" nil (expand-file-name "entry" directory) nil 'silent)
        (setq buffer (dired-noselect directory))
        (with-current-buffer buffer
          (prin1 (list 'open (nreverse observations) (buffer-modified-p)))
          (terpri)
          (setq observations nil)
          (revert-buffer)
          (prin1 (list 'revert (nreverse observations) (buffer-modified-p)))
          (terpri)
          (setq observations nil)
          (dired-sort-toggle-or-edit nil)
          (prin1 (list 'sort (nreverse observations) (buffer-modified-p)))
          (terpri)
          (setq observations nil)
          (let ((inhibit-modification-hooks t))
            (revert-buffer))
          (prin1 (list 'inhibited (nreverse observations) (buffer-modified-p)))
          (terpri)))
    (when buffer (kill-buffer buffer))
    (delete-directory directory t)))

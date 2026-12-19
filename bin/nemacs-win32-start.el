;;; nemacs-win32-start.el --- native Windows GUI startup -*- lexical-binding: t; -*-

;; This file is loaded by `nemacs-win32.cmd' after the image is restored.
(when (fboundp 'nemacs-user-snapshot-reinit)
  (nemacs-user-snapshot-reinit))
(when (and (not (fboundp 'nemacs-user-snapshot-reinit))
           (fboundp 'nemacs-runtime-dump-reinit))
  (nemacs-runtime-dump-reinit))

(unless (and (eq system-type 'windows-nt)
             (boundp 'system-configuration)
             (string-match-p "\\`x86_64-.*-windows-\\(msvc\\|gnu\\)\\'"
                             system-configuration))
  (error "nemacs-win32: expected the Win64 standalone image"))
(setq emacs-os-explicit-system-type 'windows-nt
      emacs-os-explicit-system-configuration system-configuration
      system-type 'windows-nt)

;; GNU w32.c init_environment: without HOME, the home directory is %APPDATA%.
(let ((home (getenv "HOME")) (appdata (getenv "APPDATA")))
  (when (and (or (null home) (equal home "")) appdata (not (equal appdata "")))
    (setenv "HOME" (subst-char-in-string ?\\ ?/ appdata))))

(let* ((root (expand-file-name (getenv "NELISP_HOME")))
       (etc (expand-file-name "vendor/emacs-etc" root)))
  ;; Rebase the packed image's build-machine paths onto the deployed tree.
  (when (fboundp 'nemacs-runtime-image-setup-paths)
    (nemacs-runtime-image-setup-paths root))
  (when (file-directory-p etc)
    (setq data-directory (file-name-as-directory etc)))
  (require 'nemacs-main)
  ;; Win32 has no native file-dialog provider in this frontend.  Keep GNU's
  ;; read-file-name on the shared minibuffer instead of routing to x-file-dialog.
  (setq use-file-dialog nil)
  (setq initial-window-system 'w32)
  (setq nemacs-main-options
        (list :frontend 'win32
              :driver 'nelisp
              :frontend-directory
              (expand-file-name "packages/nelisp-gui-win32/src/" root)
              :home root
              :command-line
              (append
               (when (equal (getenv "NEMACS_WIN32_NO_INIT") "1")
                 (list "-Q"))
               (let ((file (getenv "NEMACS_WIN32_FILE")))
                 (when (and file (not (equal file "")))
                   (list file))))))
  (nemacs-main))

;;; nemacs-win32-start.el ends here

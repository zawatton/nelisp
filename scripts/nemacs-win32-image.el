;;; nemacs-win32-image.el --- bake the native Windows GUI image -*- lexical-binding: t; -*-

;; From a Win64 NeLisp PE, set NELISP_HOME to the deployed repository root,
;; NEMACS_WIN32_BOOTSTRAP to its stock bootstrap bundle, and
;; NEMACS_WIN32_DUMP_OUT to the output image.  Then run:
;;   nelisp.exe --load scripts/nemacs-win32-image.el
;; The PE must include the current Windows drive-root path primitive from the
;; standalone prelude; rebuild it if the assertion below fails.

(defun nemacs-win32-image--required-env (name)
  (let ((value (getenv name)))
    (unless (and value (not (equal value "")))
      (error "nemacs-win32-image: set %s" name))
    value))

(let* ((raw-root (nemacs-win32-image--required-env "NELISP_HOME"))
       (bootstrap (nemacs-win32-image--required-env
                   "NEMACS_WIN32_BOOTSTRAP"))
       (output (nemacs-win32-image--required-env "NEMACS_WIN32_DUMP_OUT")))
  (unless (and (boundp 'system-configuration)
               (or (eq system-type 'windows-nt)
                   (string-match-p
                    "\\`x86_64-.*-windows-\\(msvc\\|gnu\\)\\'"
                    system-configuration)))
    (error "nemacs-win32-image: run from a Win64 Windows NeLisp PE"))
  ;; The early bootstrap can publish a host-like `system-type' before the
  ;; preloader restores the target identity.  The compiled PE configuration
  ;; is the authoritative target check here.
  (setq emacs-os-explicit-system-type 'windows-nt
        emacs-os-explicit-system-configuration system-configuration
        system-type 'windows-nt)
  (let ((root (directory-file-name (expand-file-name raw-root))))
  (unless (equal (directory-file-name "C:/") "C:/")
    (error "nemacs-win32-image: stale PE; rebuild with the fixed Windows path prelude"))
  (setq emacs-os-explicit-system-type 'windows-nt
        emacs-os-explicit-system-configuration system-configuration
        default-directory (file-name-as-directory root))
  (dolist (name '("nemacs-runtime-process-preload.el"
                  "nemacs-runtime-frame-tab-preload.el"
                  "nemacs-runtime-image-preload.el"))
    (load (expand-file-name (concat "scripts/" name) root) nil t t))
  (nemacs-runtime-image-preload-batch root bootstrap)
  ;; The bundle's load path names the build tree, where the vendored Lisp sits
  ;; in "vendor-build".  Point it at this tree before the first reinit records
  ;; the path it relocates at startup.
  (let ((base (file-name-as-directory root)) paths)
    (dolist (path load-path)
      (let ((new (cond ((string-prefix-p base path) path)
                       ((string-match "/vendor-build/\\(.+\\)\\'" path)
                        (concat base "vendor/" (match-string 1 path))))))
        (when (and new (file-directory-p new) (not (member new paths)))
          (push new paths))))
    (setq load-path (nreverse paths)))
  (load (expand-file-name "scripts/nemacs-runtime-dump-reinit.el" root)
        nil t t)
  (nemacs-runtime-dump-reinit)
  (dolist (directory '("lisp" "packages/nl-ffi/src"
                       "packages/nelisp-gui-win32/src"))
    (add-to-list 'load-path (expand-file-name directory root)))
  ;; GNU preloads this on Windows.  Startup needs its
  ;; `w32-untranslated-canonical-name' to find nested load-path directories,
  ;; because `file-attributes' reports inode 0 for all of them here.
  (load (expand-file-name "vendor/emacs-lisp/dos-w32.el" root) nil t t)
  ;; Native Windows process backend: pipes, CreateProcessW, GNU's shell and
  ;; executable rules.  The facade hooks in emacs-process.el are part of the
  ;; bootstrap bundle; this installs the Windows implementation behind them.
  (load (expand-file-name "packages/emacs-lib-core/src/emacs-process-windows.el"
                          root)
        nil t t)
  (emacs-process-windows-install)
  ;; The bundle records its build-time vendor directory here; startup only
  ;; moves paths that point into this tree.
  (let ((etc (expand-file-name "vendor/emacs-etc/" root)))
    (when (file-directory-p etc)
      (setq data-directory etc
            doc-directory etc
            charset-map-path (list (expand-file-name "charsets" etc)))))
  (require 'nelisp-gui-win32)
  (unless (and (fboundp 'nemacs-main)
               (fboundp 'nelisp-gui-win32-run)
               (null nelisp-gui-win32--handle)
               (null nelisp-gui-win32--dll)
               (not (or (featurep 'evil) (featurep 'magit)
                        (featurep 'skk))))
    (error "nemacs-win32-image: GUI stock-image scope assertion failed"))
  (dolist (library '("org" "ox-html" "japan-util" "dired"))
    (unless (string-prefix-p (file-name-as-directory root)
                             (or (locate-library library) ""))
      (error "nemacs-win32-image: %s is not found in the deployed tree" library)))
  (princ "WIN32_GUI_STOCK_IMAGE_READY\n")
  (nelisp--arena-dump-image-stream output)))
(kill-emacs 0)

;;; nemacs-win32-image.el ends here

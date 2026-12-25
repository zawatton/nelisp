;;; par-gui-sidecar-load.el --- GUI sidecar selection on both entries -*- lexical-binding: t; -*-

(require 'cl-lib)

(defvar par-gui-sidecar-root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))
(defvar par-gui-sidecar-entry-forms nil)
(defvar nemacs-main-gui-frontend-feature)
(defvar nemacs-main-gui-frontend-function)
(defvar nemacs-gnu-startup-frame-open-function)

(defun par-gui-sidecar-run-late ()
  "Model frontend initialization that loads another GUI module."
  (require 'par-gui-sidecar-late-fixture))

;; Read only the production entry functions, without loading the editor into
;; GNU.  Renaming isolates this row from a restored NeLisp editor's cells.
(with-temp-buffer
  (insert-file-contents
   (expand-file-name "packages/emacs-lib-core/src/nemacs-main.el" par-gui-sidecar-root))
  (goto-char (point-min))
  (condition-case nil
      (while t
        (let ((form (read (current-buffer))))
          (when (and (eq (car-safe form) 'defun)
                     (memq (cadr form) '(nemacs-main nemacs-main--open-gui-frontend)))
            (setcar (cdr form)
                    (if (eq (cadr form) 'nemacs-main)
                        'par-gui-sidecar-main 'par-gui-sidecar-open))
            (push form par-gui-sidecar-entry-forms))))
    (end-of-file nil)))
(dolist (form par-gui-sidecar-entry-forms) (eval form t))

(let* ((directory (make-temp-file "par-gui-sidecars-" t))
       (source (expand-file-name "par-gui-sidecar-fixture.el" directory))
       (compiled (concat source "c"))
       (late-source (expand-file-name "par-gui-sidecar-late-fixture.el" directory))
       (late-compiled (concat late-source "c"))
       (load-path (cons directory load-path))
       (load-prefer-newer nil)
       (native-window (and (fboundp 'emacs-window-selected-window)
                           (emacs-window-selected-window)))
       (nemacs-main-gui-frontend-feature 'par-gui-sidecar-fixture)
       (nemacs-main-gui-frontend-function #'par-gui-sidecar-run-late))
  (unwind-protect
      (progn
        (with-temp-file source
          (insert ";;; -*- lexical-binding: t; -*-\n"
                  "(defun par-gui-sidecar-origin () 'source)\n"
                  "(provide 'par-gui-sidecar-fixture)\n"))
        ;; GNU 31.1 byte-compile of (lambda () 'sidecar), stored inline so
        ;; NeLisp runs exactly the same GNU-produced bytes as the oracle.
        (with-temp-file compiled
          (insert ";ELC\037\000\000\000\n;;; Compiled\n;;; in Emacs version 31.1\n"
                  "(defalias 'par-gui-sidecar-origin #[0 \"\\300\\207\" [sidecar] 1])\n"
                  "(provide 'par-gui-sidecar-fixture)\n"))
        (with-temp-file late-source
          (insert ";;; -*- lexical-binding: t; -*-\n"
                  "(defun par-gui-sidecar-late-origin () 'source)\n"
                  "(provide 'par-gui-sidecar-late-fixture)\n"))
        (with-temp-file late-compiled
          (insert ";ELC\037\000\000\000\n;;; Compiled\n;;; in Emacs version 31.1\n"
                  "(defalias 'par-gui-sidecar-late-origin #[0 \"\\300\\207\" [sidecar] 1])\n"
                  "(provide 'par-gui-sidecar-late-fixture)\n"))
        (cl-letf (((symbol-function 'nemacs-main-option)
                   (lambda (key &optional default)
                     (pcase key (:frontend 'xcb) (:driver 'host) (_ default))))
                  ((symbol-function 'nemacs-main--startup-timeline-reset) #'ignore)
                  ((symbol-function 'nemacs-main--relocate-load-path) #'ignore)
                  ((symbol-function 'nemacs-main--startup) #'ignore)
                  ((symbol-function 'emacs-init-load-command-features) #'ignore)
                  ((symbol-function 'nemacs-main--init-keymap) #'ignore)
                  ((symbol-function 'nemacs-main--add-frontend-directory) #'ignore)
                  ((symbol-function 'nelisp-gui-frontend-open) #'par-gui-sidecar-run-late)
                  ((symbol-function 'nemacs-main--sync-selected-window-buffer) #'ignore)
                  ((symbol-function 'emacs-window-buffer) #'ignore)
                  ((symbol-function 'emacs-window-selected-window) (lambda () native-window)))
          (dolist (entry '(par-gui-sidecar-open par-gui-sidecar-main))
            (dolist (newer '(sidecar source))
              (setq features (delq 'par-gui-sidecar-late-fixture
                                   (delq 'par-gui-sidecar-fixture features)))
              (set-file-times source '(27000 1 0 0))
              (set-file-times compiled (if (eq newer 'sidecar)
                                          '(27000 2 0 0) '(27000 0 0 0)))
              (set-file-times late-source '(27000 1 0 0))
              (set-file-times late-compiled (if (eq newer 'sidecar)
                                               '(27000 2 0 0) '(27000 0 0 0)))
              (funcall entry)
              (prin1 (list entry newer (par-gui-sidecar-origin)
                           (byte-code-function-p (symbol-function 'par-gui-sidecar-origin))
                           (par-gui-sidecar-late-origin)
                           (byte-code-function-p (symbol-function 'par-gui-sidecar-late-origin))
                           load-prefer-newer))
              (terpri)))))
    (setq features (delq 'par-gui-sidecar-late-fixture
                                   (delq 'par-gui-sidecar-fixture features)))
    (delete-directory directory t)))

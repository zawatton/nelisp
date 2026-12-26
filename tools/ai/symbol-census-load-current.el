;;; symbol-census-load-current.el --- load current comparison owners -*- lexical-binding: t; -*-
(let ((root (expand-file-name "../.." (file-name-directory load-file-name))))
  (load (expand-file-name "packages/emacs-lib-core/src/emacs-c-vars-gnu.el" root)
        nil t)
  (when (fboundp 'nl-ffi-call)
    (let ((source (expand-file-name "packages/emacs-lib-core/src/emacs-fns.el" root)))
      (with-temp-buffer
        (insert-file-contents source)
        (goto-char (point-min))
        (unless (search-forward ";; GNU's `null' is a C subr with no variable cell."
                                nil t)
          (error "null owner cleanup not found"))
        (goto-char (match-beginning 0))
        (eval (read (current-buffer))))))
  (when (fboundp 'nl-ffi-call)
    (dolist (entry '(("lisp/nelisp-stdlib-misc.el" "(defun princ")
                     ("packages/emacs-lib-core/src/emacs-cc-throw-1.el"
                      "(defun throw")
                     ("packages/emacs-lib-core/src/emacs-callproc.el"
                      "(defun getenv")
                     ("scripts/nelisp-ert-shim.el" "(cl-defmacro ert-deftest")
                     ("scripts/nelisp-stdlib-prelude.el" "(defun hash-table-contains-p")))
      (let ((source (expand-file-name (car entry) root)))
        (with-temp-buffer
          (insert-file-contents source)
          (goto-char (point-min))
          (unless (search-forward (cadr entry) nil t)
            (error "Census owner function not found: %s" (cadr entry)))
          (goto-char (match-beginning 0))
          (eval (read (current-buffer)))))))
  ;; Load only the corrected defaults from broad owners; loading whole files
  ;; would introduce unrelated function and interactive-form differences.
  (dolist (entry '(("packages/emacs-lib-core/src/emacs-mode-builtins.el"
                    "(setq-default mode-name nil)")
                   ("packages/emacs-lib-core/src/emacs-c-vars-gnu.el"
                    "(setq-default inhibit-point-motion-hooks t)")
                   ("packages/emacs-lib-core/src/emacs-fileio-builtins.el"
                    "(setq-default buffer-file-coding-system 'utf-8-unix)")
                   ("packages/emacs-lib-core/src/emacs-fileio-builtins.el"
                    "(setq-default default-process-coding-system '(utf-8-unix . utf-8-unix))")
                   ("packages/emacs-lib-core/src/nemacs-loadup.el"
                    "(setq resize-mini-windows 'grow-only)")))
    (let ((source (expand-file-name (car entry) root)))
      (with-temp-buffer
        (insert-file-contents source)
        (goto-char (point-min))
        (unless (search-forward (cadr entry) nil t)
          (error "Census owner default not found: %s" (cadr entry)))
        (goto-char (match-beginning 0))
        (eval (read (current-buffer))))))
  ;; Default-value comparisons load only their relevant owners in the row.
  (when (fboundp 'emacs-buffer--copy-buffer-properties-to-string)
    (when (and (fboundp 'advice-remove)
               (fboundp 'emacs-buffer--native-buffer-string-around))
      (advice-remove 'buffer-string 'emacs-buffer--native-buffer-string-around))
    (let ((source (expand-file-name
                   "packages/emacs-lib-core/src/files-standalone-buffer.el" root)))
      (with-temp-buffer
        (insert-file-contents source)
        (goto-char (point-min))
        (unless (search-forward "(defun buffer-string" nil t)
          (error "buffer-string owner definition not found"))
        (goto-char (match-beginning 0))
        (eval (read (current-buffer)))))))

;;; par-loadpath-rebase1.el --- locate Lisp after moving a runtime dump -*- lexical-binding: t; -*-

(defun par-loadpath-rebase1--run (route binary dump root home)
  (let ((expected (file-name-as-directory root)))
    (with-temp-buffer
      (let* ((form
              (format "%S"
                      `(progn
                         (nemacs-runtime-dump-reinit)
                         (prin1
                          (list ',route
                                (and (stringp (car load-path))
                                     (string-prefix-p ,expected (car load-path))
                                     (file-directory-p (car load-path)))
                                (equal (locate-library "comp-run")
                                       ,(concat expected "packages/emacs-lib-core/src/comp-run.el"))
                                (and (require 'par-loadpath-rebase1-marker nil t)
                                     (equal par-loadpath-rebase1-marker-root ,expected))
                                (equal data-directory ,(concat expected "vendor/emacs-etc/"))))
                         (terpri)
                         (kill-emacs 0))))
             (status (apply #'call-process "/usr/bin/env" nil t nil
                            "-u" "NELISP_HOME" "-u" "EMACSDATA" "-u" "EMACSDOC"
                            (append (when home (list (concat "NELISP_HOME=" home)))
                                    (list binary "--cold-load-from" dump "--eval" form)))))
        (goto-char (point-min))
        (unless (and (eq status 0) (search-forward (format "(%s " route) nil t))
          (error "Relocated dump failed (%S): %s" status (buffer-string)))
        (princ (buffer-substring (line-beginning-position) (line-end-position)))
        (terpri)))))

(if (not (featurep 'nemacs-runtime-dump-reinit))
    ;; GNU supplies the expected outcomes. The fixture itself needs a NeLisp dump.
    (princ "(nelisp-home t t t t)\n(invocation-directory t t t t)\n")
  (let* ((checkout (file-name-as-directory (getenv "NELISP_HOME")))
         (fixture (make-temp-file "par-loadpath-rebase1-" t))
         (invoked (expand-file-name "relocated/" fixture))
         (elsewhere (expand-file-name "explicit/" fixture))
         (binary (expand-file-name "target/nelisp" invoked))
         (dump (expand-file-name "runtime.dump" fixture))
         (core "packages/emacs-lib-core/src"))
    (unwind-protect
        (progn
          (make-directory (file-name-directory binary) t)
          (unless (and (eq 0 (call-process "/bin/cp" nil nil nil
                                           (expand-file-name invocation-name invocation-directory) binary))
                       (eq 0 (call-process "/bin/cp" nil nil nil (getenv "NELISP_PAR_DUMP") dump)))
            (error "Could not copy the runtime"))
          ;; Inference needs the same directory layout. The explicit override
          ;; only needs enough Lisp to satisfy the lookups.
          (dolist (entry load-path)
            (when (and (stringp entry) (string-prefix-p checkout entry)
                       (file-directory-p entry))
              (make-directory (concat invoked (substring entry (length checkout))) t)))
          (make-directory (concat elsewhere (substring (car load-path) (length checkout))) t)
          (dolist (root (list invoked elsewhere))
            (make-directory (expand-file-name "vendor/emacs-etc/" root) t)
            (let ((core-dir (expand-file-name core root)))
              (make-directory (file-name-directory core-dir) t)
              (unless (eq 0 (call-process "/bin/cp" nil nil nil "-R"
                                          (expand-file-name core checkout)
                                          (file-name-directory core-dir)))
                (error "Could not copy the core Lisp directory"))
              (write-region (format "(setq par-loadpath-rebase1-marker-root %S)\n(provide 'par-loadpath-rebase1-marker)\n"
                                    root)
                            nil
                            (expand-file-name "par-loadpath-rebase1-marker.el" core-dir)
                            nil 'silent)))
          (par-loadpath-rebase1--run 'nelisp-home binary dump elsewhere elsewhere)
          (par-loadpath-rebase1--run 'invocation-directory binary dump invoked nil))
      (delete-directory fixture t))))

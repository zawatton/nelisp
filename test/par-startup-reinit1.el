;;; par-startup-reinit1.el --- runtime dump relocation and path helpers -*- lexical-binding: t; -*-

(defvar invocation-directory)
(defvar native-comp-enable-subr-trampolines)
(defvar nemacs-runtime-dump-reinit--bake-root)
(defvar nemacs-runtime-dump-reinit--lisp-subdirectories)

;; GNU exercises the checkout source even if another reinit provided the
;; feature. NeLisp exercises the definitions that shipped in the dump.
(unless (and (fboundp 'nelisp--closure-cons)
             (featurep 'nemacs-runtime-dump-reinit))
  (load (expand-file-name "../scripts/nemacs-runtime-dump-reinit.el"
                          (file-name-directory load-file-name))
        nil t t))

(defun par-startup-reinit1--row (name paths expected)
  ;; GNU's system-name trampoline would need comp-run from the real load path.
  (let ((load-path paths)
        (native-comp-enable-subr-trampolines nil))
    (nemacs-runtime-dump-reinit)
    (prin1 (list name (equal load-path expected)
                 (equal load-path (reverse expected))))
    (terpri)))

(let* ((fixture (make-temp-file "par-startup-reinit1-" t))
       (root (expand-file-name "current/" fixture))
       (old (expand-file-name "foreign/" fixture))
       (invocation-directory (concat root "target/"))
       (lisp (concat root "lisp"))
       (src (concat root "src"))
       (vendor (concat root "vendor/nested"))
       (package (concat root "packages/example/src"))
       (foreign-lisp (concat old "lisp/"))
       (foreign-src (concat old "src"))
       (outside (concat (directory-file-name old) "-site/lisp"))
       (paths (list foreign-lisp nil outside foreign-src foreign-lisp))
       (expected (list (file-name-as-directory lisp) nil outside src
                       (file-name-as-directory lisp)))
       (case-fold-search nil)
       (process-environment (copy-sequence process-environment))
       (nemacs-runtime-dump-reinit--bake-root nil)
       (nemacs-runtime-dump-reinit--lisp-subdirectories nil))
  (unwind-protect
      (progn
        (setenv "NELISP_HOME" nil)
        (dolist (dir (list invocation-directory lisp src vendor package
                           foreign-lisp foreign-src (expand-file-name outside)))
          (make-directory dir t))
        (write-region "" nil (concat root "regular-file") nil 'silent)
        (prin1 (list 'file-directory-p (file-directory-p lisp)
                     (file-directory-p (concat root "packages/missing/src"))
                     (file-directory-p (concat root "regular-file"))))
        (terpri)
        (prin1 (list 'string-prefix-p (string-prefix-p root lisp)
                     (string-prefix-p root foreign-lisp)
                     (string-prefix-p "Ab" "abc" t)))
        (terpri)
        (let ((pattern (concat "\\`\\(.*?/\\)\\(lisp\\|src\\|scripts\\|standalone-compat"
                               "\\|packages/[^/]+/[^/]+\\|vendor/.+?\\)/?\\'")))
          (prin1 (list 'string-match (string-match pattern foreign-lisp)
                       (match-string 2 foreign-lisp) (match-string 3 foreign-lisp)
                       (string-match pattern (concat old "unknown"))))
          (terpri))
        (let ((load-path paths))
          (nemacs-runtime-dump-reinit--record-load-path old))
        (par-startup-reinit1--row 'invoked paths expected)
        (setenv "NELISP_HOME" (concat root "regular-file"))
        (par-startup-reinit1--row 'invalid-home paths expected)
        (delete-directory src)
        (par-startup-reinit1--row 'no-matching-tree paths paths)
        (setenv "NELISP_HOME" root)
        (par-startup-reinit1--row 'explicit-home paths expected))
    (delete-directory fixture t)))

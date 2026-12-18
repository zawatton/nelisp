;;; par-startup-reinit1.el --- runtime dump relocation and path helpers -*- lexical-binding: t; -*-

(defvar invocation-directory)
(defvar nemacs-runtime-dump-reinit--local-path)
(defvar nemacs-runtime-dump-reinit--path-matches)
(defvar nemacs-runtime-dump-reinit--path-fold)
(defvar native-comp-enable-subr-trampolines)

(unless (featurep 'nemacs-runtime-dump-reinit)
  (load (expand-file-name "../scripts/nemacs-runtime-dump-reinit.el"
                          (file-name-directory load-file-name))
        nil t t))

(defun par-startup-reinit1--row (name paths expected)
  (let ((load-path paths))
    (nemacs-runtime-dump-reinit)
    (prin1 (list name (equal load-path expected)
                 (equal load-path (reverse expected))))
    (terpri)))

(prin1 (list 'startup-buffer-directories
             (let ((valid t))
               (dolist (buffer (buffer-list))
                 (let ((directory (buffer-local-value 'default-directory buffer)))
                   (unless (and (stringp directory)
                                (file-name-absolute-p directory)
                                (equal directory (file-name-as-directory directory)))
                     (setq valid nil))))
               valid)))
(terpri)

(let* ((fixture (make-temp-file "par-startup-reinit1-" t))
       (process-environment (copy-sequence process-environment))
       ;; Reinit rebinds host subrs. Their trampoline compiler cannot load
       ;; comp-run through the deliberately synthetic load-path below.
       (native-comp-enable-subr-trampolines nil)
       (root (expand-file-name "current/" fixture))
       (old (expand-file-name "foreign/" fixture))
       (invocation-directory (concat root "target/"))
       (lisp (concat root "lisp"))
       (src (concat root "src"))
       (vendor (concat root "vendor/nested"))
       (package (concat root "packages/example/src"))
       (foreign-lisp (concat old "lisp/"))
       (foreign-src (concat old "src"))
       (unmatched (concat old "unknown"))
       (missing (concat old "packages/missing/src"))
       (backslash-src (subst-char-in-string ?/ ?\\ foreign-src))
       (local-backslash (subst-char-in-string ?/ ?\\ lisp))
       (case-fold-search nil)
       (nemacs-runtime-dump-reinit--local-path nil)
       (nemacs-runtime-dump-reinit--path-matches nil)
       (nemacs-runtime-dump-reinit--path-fold nil))
  (unwind-protect
      (progn
        ;; Exercise the invocation-directory fixtures, not the gate's tree.
        (setenv "NELISP_HOME" nil)
        (setenv "EMACSLOADPATH" nil)
        (dolist (dir (list invocation-directory lisp src vendor package
                           foreign-lisp foreign-src))
          (make-directory dir t))
        (write-region "" nil (concat root "regular-file") nil 'silent)
        (prin1 (list 'file-directory-p (file-directory-p lisp)
                     (file-directory-p missing)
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
                       (string-match pattern unmatched)))
          (terpri))
        (let ((load-path (list lisp src)))
          (when (fboundp 'nemacs-runtime-dump-reinit--record-load-path)
            (nemacs-runtime-dump-reinit--record-load-path root))
          (par-startup-reinit1--row 'in-tree (copy-sequence load-path) (list lisp src)))
        (let ((load-path (list foreign-lisp foreign-src (concat old "vendor/nested/")
                               (concat old "packages/example/src") unmatched)))
          (when (fboundp 'nemacs-runtime-dump-reinit--record-load-path)
            (nemacs-runtime-dump-reinit--record-load-path old))
          (par-startup-reinit1--row 'foreign (copy-sequence load-path)
                                  (list lisp src vendor package unmatched)))
        (par-startup-reinit1--row
         'mixed (list lisp unmatched foreign-src missing) (list lisp unmatched src missing))
        (let ((invocation-directory
               (subst-char-in-string ?/ ?\\ invocation-directory)))
          (par-startup-reinit1--row 'backslash (list local-backslash backslash-src)
                                  (list local-backslash src)))
        (par-startup-reinit1--row
         'duplicates (list lisp src lisp foreign-lisp src) (list lisp src))
        (par-startup-reinit1--row
         'non-string (list nil 'marker foreign-src '(a b) nil '(a b))
         (list nil 'marker src '(a b))))
    (delete-directory fixture t)))

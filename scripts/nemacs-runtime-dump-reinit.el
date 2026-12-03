;;; nemacs-runtime-dump-reinit.el --- per-process init after a runtime dump load -*- lexical-binding: nil; -*-

;; Loaded into the heap just before the runtime dump is written.  The driver
;; already re-derives argv, the environment, `default-directory' and the
;; environment-keyed directories on every `--cold-load-from' boot; this adds
;; what it does not own.

(defvar nemacs-runtime-dump-reinit--tree-variables
  '(data-directory doc-directory charset-map-path image-load-path
    widget-image-directory tutorial-directory
    nelisp-standalone--backquote-file)
  "Variables whose values hold paths into the tree the image was baked in.")

(defun nemacs-runtime-dump-reinit--relocate (value old new)
  "Return VALUE with the directory prefix OLD replaced by NEW.
VALUE is a string or a list of strings; anything else is returned as is."
  (cond
   ((and (stringp value) (string-prefix-p old value))
    (concat new (substring value (length old))))
   ((and (consp value) (proper-list-p value))
    (mapcar (lambda (v) (nemacs-runtime-dump-reinit--relocate v old new))
            value))
   (t value)))

(defun nemacs-runtime-dump-reinit--relocate-tree ()
  "Point baked etc/ paths at the tree this process runs from.
The image records the bake tree in `data-directory' and friends (GNU
computes them per process in callproc.c init_callproc).  The running
tree is the one whose vendored backquote.el is on `load-path'; EMACSDATA
and EMACSDOC override, as in GNU."
  (let* ((bq (and (boundp 'data-directory) (stringp data-directory)
                  (locate-library "backquote")))
         (new-etc (and bq (expand-file-name
                           "../../emacs-etc/" (file-name-directory bq))))
         (old-etc (and (stringp data-directory)
                       (file-name-as-directory data-directory))))
    (when (and new-etc old-etc (file-directory-p new-etc)
               (not (string= new-etc old-etc))
               (string-suffix-p "/vendor/emacs-etc/" old-etc))
      (let ((old-root (substring old-etc 0 (- (length old-etc)
                                              (length "vendor/emacs-etc/"))))
            (new-root (substring new-etc 0 (- (length new-etc)
                                              (length "vendor/emacs-etc/")))))
        (dolist (var nemacs-runtime-dump-reinit--tree-variables)
          (when (boundp var)
            (set-default var (nemacs-runtime-dump-reinit--relocate
                              (default-value var) old-root new-root))))))
    (let ((data (getenv "EMACSDATA")) (doc (getenv "EMACSDOC")))
      (when (and data (> (length data) 0))
        (setq data-directory (file-name-as-directory data)))
      (when (and doc (> (length doc) 0) (boundp 'doc-directory))
        (setq doc-directory (file-name-as-directory doc))))))

(defun nemacs-runtime-dump-reinit--relocate-load-path ()
  "Point `load-path' entries of another NeLisp tree at the running tree.
The reader binary records the load path of the tree it was built in; a
reader built elsewhere and installed here would otherwise search (and
load from) that tree first, and every lookup would scan both.  The
running tree is the parent of `invocation-directory' (TREE/target/)."
  (when (and (boundp 'invocation-directory) (stringp invocation-directory)
             (boundp 'load-path))
    (let* ((invocation-directory
            (subst-char-in-string ?\\ ?/ invocation-directory))
           (root (file-name-directory
                  (directory-file-name invocation-directory)))
           (pattern (concat "\\`\\(.*?/\\)\\(lisp\\|src\\|scripts\\|standalone-compat"
                            "\\|packages/[^/]+/[^/]+\\|vendor/.+?\\)/?\\'"))
           (result nil))
      (when (file-directory-p (expand-file-name "packages" root))
        (dolist (entry load-path)
          (let* ((normalized-entry
                  (and (stringp entry)
                       (subst-char-in-string ?\\ ?/ entry)))
                 (mapped entry))
            (when (and normalized-entry
                       (not (string-prefix-p root normalized-entry))
                       (string-match pattern normalized-entry))
              (let ((candidate (concat root (match-string 2 normalized-entry))))
                (when (file-directory-p candidate)
                  (setq mapped candidate))))
            (unless (member mapped result)
              (push mapped result))))
        (setq load-path (nreverse result))))))

(defun nemacs-runtime-dump-reinit ()
  "Re-initialize per-process state that a saved heap froze.
This includes the random seed (a string argument reseeds this runtime) and
the evaluator's variable-watcher fast-path flag, which is not restored with
the Lisp watcher registry."
  (random (concat (number-to-string (emacs-pid)) "-"
                  (number-to-string (float-time))))
  (when (fboundp 'emacs-parity-misc--watcher-flag)
    (emacs-parity-misc--watcher-flag))
  (nemacs-runtime-dump-reinit--relocate-load-path)
  (nemacs-runtime-dump-reinit--relocate-tree)
  ;; files.el caches the HOME regexp in `abbreviated-home-dir' on first
  ;; use; the image holds the bake-time HOME.  GNU's startup clears it for
  ;; each process (startup.el), so `abbreviate-file-name' sees this HOME.
  (when (boundp 'abbreviated-home-dir)
    (setq abbreviated-home-dir nil))
  ;; editfns.c init_editfns sets `system-name' from this host at startup
  ;; (frame-title-format reads it); never keep the bake host's name.
  (when (fboundp 'system-name)
    (defvar system-name nil)
    (unless (get 'system-name 'nemacs-host-name-function)
      (put 'system-name 'nemacs-host-name-function (symbol-function 'system-name))
      ;; editfns.c Fsystem_name: return the variable; refresh it from the
      ;; host only while it still holds the value cached at the last
      ;; refresh (a Lisp `setq' of `system-name' wins).
      (defalias 'system-name
        (lambda ()
          "Return the host name of the machine you are running on, as a string."
          (when (eq system-name (get 'system-name 'nemacs-cached-value))
            (let ((name (condition-case nil
                            (funcall (get 'system-name 'nemacs-host-name-function))
                          (error nil))))
              (setq system-name name)
              (put 'system-name 'nemacs-cached-value name)))
          system-name)))
    (let ((name (condition-case nil
                    (funcall (get 'system-name 'nemacs-host-name-function))
                  (error nil))))
      (setq system-name name)
      (put 'system-name 'nemacs-cached-value name)))
  t)

(provide 'nemacs-runtime-dump-reinit)

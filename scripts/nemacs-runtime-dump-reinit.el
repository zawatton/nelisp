;;; nemacs-runtime-dump-reinit.el --- per-process init after a runtime dump load -*- lexical-binding: t; -*-

;; Loaded into the heap just before the runtime dump is written.  The driver
;; already re-derives argv, the environment, `default-directory' and the
;; environment-keyed directories on every `--cold-load-from' boot; this adds
;; what it does not own.

(defvar byte-compile-log-buffer)
(defvar data-directory)
(defvar doc-directory)
(defvar invocation-directory)
(defvar system-name)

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

(defvar nemacs-runtime-dump-reinit--local-path nil
  "Pair of the bake root and a snapshot of its unique tree-local load path.")

(defconst nemacs-runtime-dump-reinit--path-pattern
  (concat "\\`\\(.*?/\\)\\(lisp\\|src\\|scripts\\|standalone-compat"
          "\\|packages/[^/]+/[^/]+\\|vendor/.+?\\)/?\\'"))

(defvar nemacs-runtime-dump-reinit--path-matches nil
  "Group 2 bounds for each entry in the baked load path.")
(defvar nemacs-runtime-dump-reinit--path-fold nil
  "Value of `case-fold-search' used to compute the baked matches.")

(defun nemacs-runtime-dump-reinit--standard-search-p ()
  "Return non-nil when the relocation pattern uses ordinary regexp semantics."
  (and (not search-spaces-regexp)
       (not inhibit-changing-match-data)
       (or (not case-fold-search)
           (and (fboundp 'nlre--current-translate-table)
                (not (nlre--current-translate-table))))))

(defun nemacs-runtime-dump-reinit--normalize-path (path)
  "Use forward slashes in PATH."
  (if (string-search "\\" path) (subst-char-in-string ?\\ ?/ path) path))

(defun nemacs-runtime-dump-reinit--relocate-load-path ()
  "Point `load-path' entries of another NeLisp tree at the running tree.
The reader binary records the load path of the tree it was built in; a
reader built elsewhere and installed here would otherwise search (and
load from) that tree first, and every lookup would scan both.  The
running tree is the parent of `invocation-directory' (TREE/target/)."
  (when (and (boundp 'invocation-directory) (stringp invocation-directory)
             (boundp 'load-path))
    (let* ((invoked-from (nemacs-runtime-dump-reinit--normalize-path invocation-directory))
           (root (file-name-directory (directory-file-name invoked-from)))
           (bake-root (car nemacs-runtime-dump-reinit--local-path))
           (pattern nemacs-runtime-dump-reinit--path-pattern))
      (when (file-directory-p (expand-file-name "packages" root))
        (let ((baked (and bake-root
                          (equal load-path (cdr nemacs-runtime-dump-reinit--local-path)))))
          (unless (and baked (equal root bake-root))
            ;; Disjoint roots guarantee that every entry in the snapshot is foreign.
            (let* ((plan (when (and baked nemacs-runtime-dump-reinit--path-matches
                                    (not (string-prefix-p root bake-root))
                                    (not (string-prefix-p bake-root root))
                                    (eq case-fold-search nemacs-runtime-dump-reinit--path-fold)
                                    (nemacs-runtime-dump-reinit--standard-search-p))
                           nemacs-runtime-dump-reinit--path-matches))
                   (cached plan)
                   (last nil)
                   (result nil))
              (dolist (entry load-path)
                (let* ((candidate
                        (if cached
                            (let ((bounds (pop plan)))
                              (when bounds
                                (setq last entry)
                                (concat root (substring entry (car bounds) (cdr bounds)))))
                          (when (stringp entry)
                            (let ((path (nemacs-runtime-dump-reinit--normalize-path entry)))
                              (when (and (not (string-prefix-p root path))
                                         (string-match pattern path))
                                (concat root (match-string 2 path)))))))
                       (mapped (if (and candidate (file-directory-p candidate))
                                   candidate entry)))
                  (unless (member mapped result)
                    (push mapped result))))
              ;; Keep the match data from the last matching baked entry,
              ;; as when every entry goes through the regexp.
              (when last (string-match pattern last))
              (setq load-path (nreverse result)))))))))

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

(defun nemacs-runtime-dump-reinit--warm-font-lock-regexps (fold)
  "Compile literal font-lock matchers already loaded, with case FOLD."
  (mapatoms
   (lambda (name)
     (when (and (string-search "-font-lock-keywords" (symbol-name name))
                (boundp name))
       (let ((keywords (symbol-value name)))
         (while (consp keywords)
           (let* ((keyword (pop keywords))
                  (matcher (if (consp keyword) (car keyword) keyword)))
             (when (stringp matcher)
               ;; Syntax assertions read the live buffer map during a search.
               ;; Function matchers and evaluated keyword forms run in the mode.
               (condition-case nil
                   (nlre--nat-program-syn matcher fold)
                 (invalid-regexp nil))))))))))

(defun nemacs-runtime-dump-reinit--warm-mode-regexps ()
  "Populate the regexp caches with mode patterns already in the image."
  (with-temp-buffer
    (let ((search-spaces-regexp nil))
      (dolist (fold '(nil t))
        (let ((case-fold-search fold))
          (dolist (entry auto-mode-alist)
            (when (stringp (car entry))
              (string-match-p (car entry) "")))
          (dolist (entry interpreter-mode-alist)
            (string-match-p (concat "\\`" (car entry) "\\'") ""))
          (nemacs-runtime-dump-reinit--warm-font-lock-regexps fold)))
      ;; Magic mode rules can also be predicates. Leave those for set-auto-mode.
      (save-match-data
        (let ((case-fold-search nil))
          (dolist (entry magic-mode-alist)
            (when (stringp (car entry))
              (looking-at (car entry)))))))))

(defun nemacs-runtime-dump-reinit-prepare (root)
  "Byte-compile reinit helpers, record the load path, and warm mode regexps."
  (require 'bytecomp)
  (let ((pin-file (expand-file-name "tools/ai/compall-baked-pin.txt" root))
        (had-log (get-buffer byte-compile-log-buffer))
        (pinned nil))
    (when (file-readable-p pin-file)
      ;; Read the pin list without creating another buffer in the image.
      (let ((contents (rdf pin-file)))
        (dolist (line (split-string contents "\n" t))
          (let ((name (car (split-string line "[ \t]+" t))))
            (when (and name (not (string-prefix-p "#" name)))
              (push name pinned))))))
    ;; Shared providers are owned by their native-row or library build.
    ;; A pinned reinit helper must keep its source closure even in the seed
    ;; dump, before compall has generated its row.
    (dolist (name '(nemacs-runtime-dump-reinit--standard-search-p
                    nemacs-runtime-dump-reinit--normalize-path
                    nemacs-runtime-dump-reinit--relocate
                    nemacs-runtime-dump-reinit--relocate-tree
                    nemacs-runtime-dump-reinit--relocate-load-path
                    nemacs-runtime-dump-reinit))
      (let* ((fn (symbol-function name))
             (body (and (fboundp 'nelisp--closure-cons)
                        (nthcdr 3 (nelisp--closure-cons fn))))
             (record (and body (boundp 'nelisp--fx-table)
                          (gethash body nelisp--fx-table))))
        (unless (or (member (symbol-name name) pinned)
                    (and (vectorp record) (<= (aref record 1) -16))
                    (subrp fn) (byte-code-function-p fn)
                    (byte-code-function-p (byte-compile name)))
          (error "Failed to byte-compile runtime startup function %S" name))))
    ;; The byte compiler creates a log buffer even for a successful bake.
    ;; Drop its directory binding before killing it so that cold file tests
    ;; do not have to walk an extra buffer-local cell.
    (unless had-log
      (let ((log (get-buffer byte-compile-log-buffer)))
        (when log
          (with-current-buffer log (kill-local-variable 'default-directory))
          (kill-buffer log)))))
  (nemacs-runtime-dump-reinit--record-load-path root)
  (nemacs-runtime-dump-reinit--warm-mode-regexps))

(defun nemacs-runtime-dump-reinit--record-load-path (root)
  "Record the baked load path and its relocation matches for ROOT."
  (let ((root (file-name-as-directory
               (nemacs-runtime-dump-reinit--normalize-path root)))
        (seen nil))
    (setq nemacs-runtime-dump-reinit--local-path
          (when (catch 'invalid
                  (dolist (entry load-path)
                    (when (or (not (stringp entry))
                              (not (string-prefix-p root entry))
                              (member entry seen))
                      (throw 'invalid nil))
                    (push entry seen))
                  t)
            ;; Keep the snapshot independent of destructive edits to load-path.
            (cons root (mapcar #'copy-sequence load-path))))
    (setq nemacs-runtime-dump-reinit--path-fold case-fold-search
          nemacs-runtime-dump-reinit--path-matches
          (when (and nemacs-runtime-dump-reinit--local-path
                     (nemacs-runtime-dump-reinit--standard-search-p))
            (save-match-data
              (catch 'invalid
                (let (matches)
                  (dolist (entry load-path)
                    (when (string-search "\\" entry)
                      (throw 'invalid nil))
                    (push (when (string-match nemacs-runtime-dump-reinit--path-pattern entry)
                            (cons (match-beginning 2) (match-end 2)))
                          matches))
                  (nreverse matches))))))))

(provide 'nemacs-runtime-dump-reinit)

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
(defvar nelisp--lh-parked)
(defvar nelisp-boot-library-sources)
(defvar emacs-fns--canonical-directory-cache)
(defvar emacs-process-posix--environment-cache)
(defvar native-comp-eln-load-path)
(defvar nelisp--default-eln-load-path)
(defvar nelisp-bootstrap-bytecode-directory nil)
(defvar nelisp-bootstrap-source-provider-names nil)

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
  ;; Repair retained buffer directories during the existing startup pass.
  ;; Avoid another top-level helper in the dump's captured environments.
  (let ((directory (file-name-as-directory
                    ;; GNU keeps the default cell nil and the startup directory
                    ;; in the current buffer; the cold driver sets the default.
                    (expand-file-name (or (default-value 'default-directory)
                                          default-directory)))))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (unless (and (stringp default-directory)
                     (file-name-absolute-p default-directory))
          (setq default-directory directory)))))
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

(defvar nemacs-runtime-dump-reinit--relative-autoloads nil
  "Autoload symbols whose file names are relative to the installation root.")

(defvar nemacs-runtime-dump-reinit--relative-path-variables nil
  "Additional global path variables discovered while finalizing an image.")
(defvar nemacs-runtime-dump-reinit--relative-docrefs nil
  "Materialized documentation references awaiting installation-root expansion.")

(defun nemacs-runtime-dump-reinit--package-path (path root bake memo)
  "Convert PATH once, preserving shared filename identity through MEMO."
  (or (gethash path memo)
      (let ((mapped (if bake (file-relative-name path root)
                      (expand-file-name path root))))
        (puthash path mapped memo)
        mapped)))

(defun nemacs-runtime-dump-reinit--save-doc-path (value root memo)
  "Relativize VALUE's materialized documentation file, retaining its identity."
  (when (and (consp value) (stringp (car value)) (integerp (cdr value))
             (or (string-prefix-p root (car value))
                 (string-match-p "\\`\\(?:vendor\\|build\\|packages\\|lisp\\|src\\|scripts\\)/" (car value))))
    (when (file-name-absolute-p (car value))
      (setcar value (nemacs-runtime-dump-reinit--package-path (car value) root t memo)))
    (unless (memq value nemacs-runtime-dump-reinit--relative-docrefs)
      (push value nemacs-runtime-dump-reinit--relative-docrefs))))

(defun nemacs-runtime-dump-reinit--save-nested-doc-paths (object root memo seen)
  "Relativize documentation in nested callable objects, once per object."
  (let ((todo (list object)))
    (while todo
      (let ((value (pop todo)))
        (unless (gethash value seen)
          (when (or (consp value) (vectorp value) (recordp value) (closurep value)
                    (byte-code-function-p value) (hash-table-p value) (symbolp value))
            (puthash value t seen)
            (cond
             ((symbolp value)
              (unless (eq (intern-soft (symbol-name value)) value)
                (push (symbol-plist value) todo)
                (when (boundp value) (push (symbol-value value) todo))
                (when (fboundp value) (push (symbol-function value) todo))))
             ((byte-code-function-p value)
              (when (> (length value) 4)
                (nemacs-runtime-dump-reinit--save-doc-path (aref value 4) root memo))
              (push (aref value 2) todo))
             ((and (closurep value) (not (consp value)) (fboundp 'nelisp--closure-cons))
              (when (> (length value) 4)
                (nemacs-runtime-dump-reinit--save-doc-path (aref value 4) root memo))
              (push (nelisp--closure-cons value) todo))
             ((hash-table-p value)
              (maphash (lambda (key item) (push key todo) (push item todo)) value))
             ((or (vectorp value) (recordp value) (closurep value))
              (dotimes (i (length value)) (push (aref value i) todo)))
             (t
              (push (car value) todo) (push (cdr value) todo)))))))))

(defvar nemacs-runtime-dump-reinit--relative-data-paths nil
  "Mutable list cells holding installation-relative metadata filenames.")
(defvar nemacs-runtime-dump-reinit--temporary-paths nil
  "Auto-save replacement cells and suffixes relative to the process temp dir.")

(defun nemacs-runtime-dump-reinit--package-paths (root &optional bake)
  "Prepare lazy package paths at BAKE; finalize provenance when BAKE is final.
A nil BAKE resolves saved paths against the existing executable-relative ROOT."
  (let ((memo (make-hash-table :test 'eq))
        (seen (make-hash-table :test 'eq)))
    (setq root (file-name-as-directory root))
    ;; DOC references are materialized before this final pass. Keep their
    ;; cons cells and filename sharing: the documentation cache uses identity.
    (when (eq bake 'final)
      (mapatoms
       (lambda (name)
         (when (and (boundp name)
                    (not (memq name '(default-directory invocation-directory
                                      load-file-name buffer-file-name
                                      temporary-file-directory user-emacs-directory
                                      user-init-file))))
           (let ((value (default-value name)))
             (when (and (stringp value)
                        (or (equal value (directory-file-name root))
                            (string-prefix-p root value)))
               (set-default name
                            (nemacs-runtime-dump-reinit--package-path value root t memo))
               (unless (memq name nemacs-runtime-dump-reinit--relative-path-variables)
                 (push name nemacs-runtime-dump-reinit--relative-path-variables)))))
         (let* ((cell (and (fboundp name) (symbol-function name)))
                (fn (if (eq (car-safe cell) 'macro) (cdr cell) cell)))
           (nemacs-runtime-dump-reinit--save-nested-doc-paths fn root memo seen)
           (nemacs-runtime-dump-reinit--save-nested-doc-paths (symbol-plist name) root memo seen)
           (nemacs-runtime-dump-reinit--save-doc-path
            (cond ((and (closurep fn) (> (length fn) 4)) (aref fn 4))
                  ((or (autoloadp fn) (eq (car-safe fn) 'lambda)) (nth 2 fn)))
            root memo))
         ;; Saved originals, compiler macro environments and callback tables
         ;; can hold bytecode outside a named function cell.
         (when (boundp name)
           (nemacs-runtime-dump-reinit--save-nested-doc-paths (default-value name) root memo seen))
         (let ((todo (list (get name 'custom-links))))
           (while todo
             (let ((value (pop todo)))
               (when (consp value)
                 (if (and (stringp (car value)) (string-prefix-p root (car value)))
                     (progn
                       (setcar value (nemacs-runtime-dump-reinit--package-path (car value) root t memo))
                       (push value nemacs-runtime-dump-reinit--relative-data-paths))
                   (push (car value) todo))
                 (push (cdr value) todo)))))
         (dolist (property '(function-documentation variable-documentation
                             group-documentation face-documentation))
           (nemacs-runtime-dump-reinit--save-doc-path (get name property) root memo)))))
    (when (eq bake 'final)
      ;; GNU compilation patterns can carry a file name in their source rule.
      (when (boundp 'compilation-error-regexp-alist)
        (let ((todo (list compilation-error-regexp-alist)))
          (while todo
            (let ((value (pop todo)))
              (when (consp value)
                (if (and (stringp (car value)) (string-prefix-p root (car value)))
                    (progn
                      (setcar value (nemacs-runtime-dump-reinit--package-path (car value) root t memo))
                      (push value nemacs-runtime-dump-reinit--relative-data-paths))
                  (push (car value) todo))
                (push (cdr value) todo))))))
      (when (boundp 'auto-save-file-name-transforms)
        (dolist (rule auto-save-file-name-transforms)
          (when (and (stringp (nth 1 rule))
                     (string-prefix-p (expand-file-name temporary-file-directory root) (nth 1 rule)))
            (let ((suffix (substring (nth 1 rule) (length (expand-file-name temporary-file-directory root)))))
              (push (cons (cdr rule) suffix) nemacs-runtime-dump-reinit--temporary-paths)
              (setcar (cdr rule) suffix))))))
    (unless bake
      (dolist (cell nemacs-runtime-dump-reinit--relative-data-paths)
        (setcar cell (nemacs-runtime-dump-reinit--package-path (car cell) root nil memo)))
      (setq nemacs-runtime-dump-reinit--relative-data-paths nil)
      (dolist (entry nemacs-runtime-dump-reinit--temporary-paths)
        (setcar (car entry) (concat temporary-file-directory (cdr entry))))
      (setq nemacs-runtime-dump-reinit--temporary-paths nil)
      (dolist (reference nemacs-runtime-dump-reinit--relative-docrefs)
        (unless (file-name-absolute-p (car reference))
          (setcar reference (nemacs-runtime-dump-reinit--package-path
                             (car reference) root nil memo))))
      (setq nemacs-runtime-dump-reinit--relative-docrefs nil))
    (when (or (null bake) (eq bake 'final))
      (when (boundp 'custom-current-group-alist)
        (dolist (entry custom-current-group-alist)
          (when (and (stringp (car entry))
                     (if bake (string-prefix-p root (car entry))
                       (not (file-name-absolute-p (car entry)))))
            (setcar entry (nemacs-runtime-dump-reinit--package-path (car entry) root bake memo)))))
      (when (boundp 'nelisp--vendor-bytecode-map)
        (dolist (entry nelisp--vendor-bytecode-map)
          (let ((path (nth 2 entry)))
            (when (and (stringp path)
                       (if bake (string-prefix-p root path)
                         (not (file-name-absolute-p path))))
              (setcar (nthcdr 2 entry)
                      (nemacs-runtime-dump-reinit--package-path path root bake memo))))))
      ;; Parked entries are pending provenance, not a disposable cache.
      (dolist (history (list load-history
                             (and (boundp 'nelisp--lh-parked) nelisp--lh-parked)))
        (dolist (entry history)
          ;; The bundle loads vendor files from its bytecode mirror under
          ;; build/; the file they provide is the vendor one.  Recording the
          ;; mirror makes `require-with-check' (eglot) see two providers.
          ;; The final bake settles the name, so startup matches nothing.
          (when (and bake
                     (stringp (car entry))
                     (string-match "\\`\\(\\(?:.*/\\)?\\)build/[^/]+\\.bytecode/\\(vendor/.+\\)\\'"
                                   (car entry)))
            (let ((logical (concat (match-string 1 (car entry))
                                   (match-string 2 (car entry)))))
              (when (file-exists-p (expand-file-name logical root))
                (setcar entry logical))))
          (when (and (stringp (car entry))
                     (if bake (string-prefix-p root (car entry))
                       (not (file-name-absolute-p (car entry)))))
            (setcar entry (nemacs-runtime-dump-reinit--package-path
                           (car entry) root bake memo)))))
      ;; Keep every executable-authenticated source body; only its original
      ;; filename is installation-relative while the image is on disk.
      (when (boundp 'nelisp-boot-library-sources)
        (dolist (entry nelisp-boot-library-sources)
          (let ((path (nth 1 entry)))
            (when (and (stringp path)
                       (if bake (string-prefix-p root path)
                         (not (file-name-absolute-p path))))
              (setcar (cdr entry)
                      (nemacs-runtime-dump-reinit--package-path path root bake memo))))))
      (dolist (var (delete-dups
                    (append nemacs-runtime-dump-reinit--tree-variables
                            nemacs-runtime-dump-reinit--relative-path-variables)))
        (when (boundp var)
          (let* ((value (default-value var))
                 (paths (if (stringp value) (list value)
                          (and (proper-list-p value) value)))
                 (mapped
                  (or (gethash paths memo)
                      (let ((result
                             (mapcar
                              (lambda (path)
                                (if (and (stringp path)
                                         (if bake (string-prefix-p root path)
                                           (not (file-name-absolute-p path))))
                                    (nemacs-runtime-dump-reinit--package-path path root bake memo)
                                  path)) paths)))
                        (puthash paths result memo)
                        result))))
            (when paths (set-default var (if (stringp value) (car mapped) mapped)))))))
    (when (bound-and-true-p nelisp-bootstrap-bytecode-directory)
      (when (if bake (file-name-absolute-p nelisp-bootstrap-bytecode-directory)
              (not (file-name-absolute-p nelisp-bootstrap-bytecode-directory)))
        (setq nelisp-bootstrap-bytecode-directory
              (nemacs-runtime-dump-reinit--package-path
               nelisp-bootstrap-bytecode-directory root bake memo))))
    (if bake
        (mapatoms
         (lambda (name)
           (when (fboundp name)
             (let ((fn (symbol-function name)))
               (when (and (autoloadp fn) (stringp (nth 1 fn))
                          (string-prefix-p root (nth 1 fn)))
                 (setcar (cdr fn) (nemacs-runtime-dump-reinit--package-path
                                  (nth 1 fn) root t memo))
                 (push name nemacs-runtime-dump-reinit--relative-autoloads))))))
      (dolist (name nemacs-runtime-dump-reinit--relative-autoloads)
        (let ((fn (and (fboundp name) (symbol-function name))))
          (when (and (autoloadp fn) (stringp (nth 1 fn))
                     (not (file-name-absolute-p (nth 1 fn))))
            (setcar (cdr fn) (nemacs-runtime-dump-reinit--package-path
                             (nth 1 fn) root nil memo))))))))

(defun nemacs-runtime-dump-reinit--finish-path-state (&optional freeze-process)
  "Discard only lazy filesystem and environment memos before image save."
  (dolist (var '(emacs-fns--canonical-directory-cache emacs-load--directory-prefixes))
    (when (and (boundp var) (hash-table-p (symbol-value var)))
      (clrhash (symbol-value var))))
  (dolist (var '(nelisp--file-name-home-environment
                 nelisp--file-name-base-prefix nelisp--file-name-normalized-local
                 nelisp--file-name-local-home-directory
                 emacs-process-posix--discard-symbols
                 emacs-process-posix--environment-cache))
    (when (boundp var) (set var nil)))
  ;; Preserve customized paths. The existing process initializer rebuilds
  ;; its default list from the new HOME and executable directory.
  (when (and (boundp 'native-comp-eln-load-path)
             (boundp 'nelisp--default-eln-load-path)
             (eq native-comp-eln-load-path nelisp--default-eln-load-path))
    (setq native-comp-eln-load-path nil nelisp--default-eln-load-path nil))
  (when freeze-process
    ;; The existing cold driver re-derives all of these before any user form.
    ;; Keep its inputs out of the image rather than retaining bake argv/env.
    (dolist (var '(command-line-args command-line-args-left nelisp-standalone-argv
                   nelisp--environment process-environment initial-environment
                   nelisp--initial-environment user-emacs-directory user-init-file
                   load-file-name load-true-file-name))
      (when (boundp var) (set var nil)))
    (setq invocation-directory "./target/" invocation-name "nelisp"
          temporary-file-directory "./")
    ;; A nil sentinel carries no bake cwd, like GNU buffer_defaults.directory.
    ;; Reinit fills every retained buffer from the cold driver's startup cwd.
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer (setq default-directory nil)))
    (set-default 'default-directory nil)
    ;; The compatibility buffer API retains its own defaults/local cells.
    ;; Keep their cells and indexes coherent with the core buffer values.
    (when (fboundp 'emacs-buffer-set-default)
      (emacs-buffer-set-default 'default-directory nil))
    (when (boundp 'emacs-buffer--local-indexes)
      (maphash (lambda (_ entry)
                 (let ((cell (gethash 'default-directory (cdr entry))))
                   (when cell (setcdr cell nil))))
               emacs-buffer--local-indexes))))

(defvar nemacs-runtime-dump-reinit--path-warning nil
  "Last missing installation root reported by this process.")

(defun nemacs-runtime-dump-reinit--application-p ()
  "Return non-nil if the running file is marked as an application."
  (condition-case nil
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally
         (expand-file-name invocation-name invocation-directory) nil 0 48)
        (goto-char (point-min))
        (search-forward "NLAPP1\0" nil t))
    (error nil)))

(defun nemacs-runtime-dump-reinit--relocate-load-path ()
  "Point `load-path' entries of another NeLisp tree at the running tree.
The reader binary records the load path of the tree it was built in; a
reader built elsewhere and installed here would otherwise search (and
load from) that tree first, and every lookup would scan both.  The
running tree is NELISP_HOME, or the parent of `invocation-directory'.
EMACSLOADPATH replaces the resulting path; empty elements insert defaults,
as in GNU Emacs.  Missing installations warn and retain absolute search
paths, so a bare executable cannot silently search the current directory."
  (when (and (boundp 'invocation-directory) (stringp invocation-directory)
             (boundp 'load-path))
    (let* ((invoked-from (nemacs-runtime-dump-reinit--normalize-path invocation-directory))
           (home (getenv "NELISP_HOME"))
           (root (if (and home (> (length home) 0))
                     (file-name-as-directory (expand-file-name home))
                   (file-name-directory (directory-file-name invoked-from))))
           (missing (delq nil
                          (mapcar (lambda (dir)
                                    (unless (file-directory-p (expand-file-name dir root)) dir))
                                  '("lisp" "packages"))))
           (bake-root (car nemacs-runtime-dump-reinit--local-path))
           (pattern nemacs-runtime-dump-reinit--path-pattern))
      (cond
       ;; A program with its own files (docs/executables.org) needs no tree.
       ;; Its start form sets the path.
       ((and missing (nemacs-runtime-dump-reinit--application-p))
        (setq load-path nil))
       (missing
        ;; GNU warns about a missing Lisp directory and keeps running.
        ;; Do not retain a bake root: that defeats tree-free relocation.
        (unless (equal nemacs-runtime-dump-reinit--path-warning root)
          (princ (format "Warning: NeLisp Lisp tree %s: missing %s; set NELISP_HOME or EMACSLOADPATH\n"
                         root (mapconcat #'identity missing ", "))
                 'external-debugging-output)
          (setq nemacs-runtime-dump-reinit--path-warning root))
        (setq load-path
              (mapcar (lambda (path) (expand-file-name path root))
                      (delq nil (copy-sequence load-path)))))
       (t
        (setq nemacs-runtime-dump-reinit--path-warning nil)
        (nemacs-runtime-dump-reinit--package-paths root)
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
                              (if (not (file-name-absolute-p path))
                                  (expand-file-name path root)
                                (when (and (not (string-prefix-p root path))
                                           (string-match pattern path))
                                  (concat root (match-string 2 path))))))))
                       (mapped (if (and candidate
                                        (or (not (file-name-absolute-p entry))
                                            (file-directory-p candidate)))
                                   candidate entry)))
                  (unless (member mapped result)
                    (push mapped result))))
              ;; Keep the match data from the last matching baked entry,
              ;; as when every entry goes through the regexp.
              (when last (string-match pattern last))
              (setq load-path (nreverse result)))))))
      (let ((env (getenv "EMACSLOADPATH")))
        (when env
          (let ((defaults load-path) result)
            (dolist (entry (split-string env path-separator nil))
              (setq result (append result
                                   (if (string= entry "") defaults
                                     (list (expand-file-name entry))))))
            (setq load-path result)))))))

(defun nemacs-runtime-dump-reinit ()
  "Re-initialize per-process state that a saved heap froze.
This includes the random seed (a string argument reseeds this runtime) and
the evaluator's variable-watcher fast-path flag, which is not restored with
the Lisp watcher registry."
  ;; GNU starts with a read-only *Messages*; later message logging leaves the
  ;; state of an existing buffer alone.
  (when (fboundp 'emacs-special-buffers-ensure-buffer)
    (emacs-special-buffers-ensure-buffer messages-buffer-name))
  ;; The compiler and linker search paths belong to the current process.
  (when (boundp 'nelisp-comp--available)
    (setq nelisp-comp--available 'unprobed))
  ;; Addresses resolved in the process that saved the image are stale here.
  (when (boundp 'emacs-process-windows--fn-cache)
    (setq emacs-process-windows--fn-cache nil))
  (random (concat (number-to-string (emacs-pid)) "-"
                  (number-to-string (float-time))))
  (when (fboundp 'emacs-parity-misc--watcher-flag)
    (emacs-parity-misc--watcher-flag))
  ;; Output of the process that saved the image is no reason for a newline
  ;; before the first message of this one.
  (when (boundp 'emacs-batch-stdio-pending-newline)
    (setq emacs-batch-stdio-pending-newline nil))
  ;; Source files loaded from now on expand as in GNU's `load'.
  (setq emacs-load-eager-expansion t)
  ;; The image holds bytecomp, which GNU batch has not loaded: its compiler
  ;; macros for these motions would change what a huge argument signals.
  (put 'backward-char 'compiler-macro nil)
  (put 'backward-word 'compiler-macro nil)
  (nemacs-runtime-dump-reinit--relocate-load-path)
  (nemacs-runtime-dump-reinit--relocate-tree)
  ;; The image holds the bake's terminal coding.  GNU takes it from the
  ;; locale at startup, and `char-displayable-p' reads it (so does the
  ;; ellipsis of `truncate-string-to-width').
  (when (and (boundp 'terminal-coding-system)
             (fboundp 'emacs-display--utf-8-locale-p)
             (emacs-display--utf-8-locale-p))
    (setq-default terminal-coding-system 'utf-8-unix)
    ;; So does `set-default-coding-systems' for the text of new buffers and
    ;; of processes, which `set-locale-environment' calls at startup.
    (setq-default buffer-file-coding-system 'utf-8-unix)
    (setq default-process-coding-system (cons 'utf-8-unix 'utf-8-unix)
          keyboard-coding-system 'utf-8-unix))
  (when (fboundp 'nelisp--initialize-native-cache-path)
    (nelisp--initialize-native-cache-path))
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
  (when (fboundp 'emacs-subr-extras-initialize-user-identity)
    (emacs-subr-extras-initialize-user-identity))
  ;; The Windows image holds the bake environment's shell; use this process's.
  (when (fboundp 'emacs-process-windows-init-shell)
    (emacs-process-windows-init-shell))
  ;; startup.el puts *scratch* in `initial-major-mode', in batch too.
  (let ((scratch (and (boundp 'initial-major-mode) (get-buffer "*scratch*"))))
    (when (and scratch (fboundp initial-major-mode))
      (with-current-buffer scratch
        (when (eq major-mode 'fundamental-mode)
          (funcall initial-major-mode)))))
  t)

(defconst nemacs-runtime-dump--required-fx-names
  '(nl-ffi-memory--map nl-ffi-memory--supported-p nl-ffi-memory--unmap
    nl-ffi-memory-allocate nl-ffi-memory-release
    ;; Retain r149's FX provider independently of loader path/countdown.
    files--truename-existing-local)
  "Previous-pin FX providers required in every normal runtime dump.
The r147 external-memory cohort must not depend on incidental loader calls.")

(defconst nemacs-runtime-dump--batch-fx-names
  '(emacs-frame--runtime-cell emacs-keymap-use-local-map setq-local
    cl-delete help-function-arglist rx--generate-alt
    rx--parse-any rx--string-to-intervals rx--condense-intervals
    rx--reduce-to-char-alt rx--char-alt-union rx--interval-set-union
    ;; Bodies from the public package init census on r92.
    advice--add-function advice--copy advice--make advice--normalize
    advice--normalize-place advice--tweak cl--generic-build-combined-method
    cl--generic-isnot-nnm-p cl--generic-lambda cl--generic-method-qualifiers
    cl--generic-options--inliner cl--slot-descriptor-props--inliner
    cl--struct-class-children-sym cl--struct-class-parents cl--struct-class-slots
    cl-generic--method-qualifier-p cl-ldiff cl-member cl-position
    cl-slot-descriptor-p custom-add-link custom-declare-face easy-menu-binding
    easy-menu-define-key easy-menu-get-map easy-menu-name-match
    ;; Line motion no longer warms this provider; syntax scans still need it.
    buffer-base-buffer
    ;; Prepare deletion's field-cache invalidation before the first help edit.
    nelisp-buffer--shift-text-properties-on-delete
    ;; Global Org folding removes overlays through this source provider.
    nelisp-ov--detach
    ;; Retain the external-memory providers independently of the lazy FX
    ;; compiler's allocation history while preparing this dump.
    nl-ffi-memory--supported-p nl-ffi-memory--map nl-ffi-memory--unmap
    nl-ffi-memory-allocate nl-ffi-memory-release
    ;; Artifact hashing must not depend on the dump build's cache-hit history.
    nelisp--secure-hash-helper
    easy-mmode-pretty-mode-name eldoc--supported-p
    emacs-keymap-builtins--description-events emacs-keymap-keymap-prompt
    emacs-load--artifact-source-char-at
    emacs-load--artifact-source-skip-ws-comments
    ;; Prepare the load entry and its native swap helpers before user init.
    load nelisp--load-resolved-file emacs-load--try-eln emacs-load--find-eln
    emacs-load--load-eln emacs-load--eln-cache-dirs
    emacs-load--eln-name emacs-load--eln-source-identity native-elisp-load
    emacs-load--eln-source emacs-load--eln-stems emacs-load--eln-directory-stamp
    emacs-cc-comp-2--leaf-stamp emacs-cc-comp-2--publish
    emacs-process-posix-spawn-discard files--last-extension-dot make-list
    mode-line-eol-desc mode-line-frame-control mode-line-window-control
    nelisp--apropos-filter nelisp--compare-case-context
    nelisp--ucs-prime-gnu-names run-mode-hooks rx--atomic-regexp rx--enclose
    rx--interval-set-complement rx--normalize-char-pattern rx--pcase-transform
    rx--to-expr rx-to-string ucs-names unibyte-char-to-multibyte
    ;; Original dumped bodies still compiling in public init and fxi on r95.
    emacs-cc-coding-4--attrs
    emacs-cc-coding-4--attr window-parameter
    ;; The first Japanese language switch calls these dumped definitions.
    emacs-cc-charset--encode-fn use-cjk-char-width-table set-charset-priority
    set-default-coding-systems emacs-cc-charset--fm-ref
    emacs-cc-chartab-1--uncompress-at
    ;; The canonical regexp provider is replayed after the boot install pass.
    ;; Retain its final getter record even when the packed path bypasses it.
    nlre-match-data nlre--nat-string-properties-safe-p
    nlre--nat-cache-entry nlre--nat-sm-cls nlre--nat-sm-assertions
    nlre--nat-reuse-syntax-program
    nelisp--secure-hash-helper
    nelisp--tp-broot nelisp--tp-bmin nelisp--tp-bmax
    nlre--nat-bounded-ast-width nlre--nat-bounded-window-width
    nlre--nat-sm-cls-window)
  "Dump-resident first-call compiles traced on public batch workloads.
The sample loads cl-lib, rx, help, files, cl-extra, help-fns, find-func
and tabulated-list, then exercises list deletion, argument help and rx
character alternatives.  The init profile adds original dumped bodies
seen during public Org, Evil, Magit Section, Transient, CC Mode, Python,
Tramp, Flycheck and Eat loads. The Japanese language switch prepares
charset, width-table and default-coding operations.")

(defun nemacs-runtime-dump--warm-batch-fx ()
  "Prepare and retain the batch profile's FX records in this image."
  (when (and (fboundp 'nelisp--fx-register)
             (fboundp 'nelisp--fx-register-fn)
             (nelisp--fx-active-p))
    (let ((before (nelisp--fx-count)))
      (dolist (name (append nemacs-runtime-dump--required-fx-names
                          nemacs-runtime-dump--batch-fx-names))
        (let* ((function (and (fboundp name) (symbol-function name)))
               (macro (eq (car-safe function) 'macro))
               (fn (and function
                        (let ((provider (if macro (cdr function) function)))
                          (or (nelisp--closure-cons provider) provider))))
               (body (and (eq (car-safe fn) 'closure) (nthcdr 3 fn)))
               (state (and body (gethash body nelisp--fx-table))))
          (when (and body (or (null state) (integerp state) (eq state 'none)))
            ;; A dump may hold a named closure partway through its countdown.
            ;; Registration expects a vacant slot. Preserve the original
            ;; admission state if the compiler declines the body at bake time.
            (when (integerp state) (remhash body nelisp--fx-table))
            ;; A macro's function cell wraps its closure. Register that body
            ;; anonymously, retaining the macro cell and its expansion ABI.
            ;; FORCE retries a transient `none' without opening a vacant slot.
            (condition-case nil
                (nelisp--fx-register-fn (unless macro name) fn t)
              (error nil))
            (cond
             ((vectorp (gethash body nelisp--fx-table))
              (remhash body nelisp--fx-pending))
             (state (puthash body state nelisp--fx-table))
             (t (remhash body nelisp--fx-table)))
            (setq state (gethash body nelisp--fx-table)))
          (when (and (vectorp state) (fboundp 'nelisp-nc--prepare-warm-closures))
            (when (and (not macro) (>= (aref state 1) 0)
                       (fboundp 'nelisp-nc--convert))
              (nelisp-nc--convert name fn))
            (nelisp-nc--prepare-warm-closures fn state))))
      (dolist (name nemacs-runtime-dump--required-fx-names)
        (let* ((fn (and (fboundp name)
                        (nelisp--closure-cons (symbol-function name))))
               (rec (and (eq (car-safe fn) 'closure)
                         (gethash (nthcdr 3 fn) nelisp--fx-table))))
          (unless (and (vectorp rec) (>= (length rec) 10)
                       (not (eq (aref rec 7) t))
                       (nelisp--fx-same-list-p (nth 1 fn) (aref rec 8))
                       (nelisp--fx-same-list-p (nth 2 fn) (aref rec 9)))
            (error "Required dump FX provider unavailable: %s" name))))
      (when (> (nelisp--fx-count) before)
        (garbage-collect)))))

(defvar nemacs-runtime-dump--prepared-package-closures
  (make-hash-table :test 'eq :weakness 'key)
  "Records whose inner callbacks were prepared in this bake.")

(defun nemacs-runtime-dump--package-marker-templates (ir code)
  "Keep the existing fast constructor for callbacks without binding cells.
Also verify that every recursively prepared callback has a live FX record."
  (let ((work (list (cons ir code))) (seen (make-hash-table :test 'eq)))
    (while work
      (let* ((entry (pop work)) (code (cdr entry)) (todo (list (car entry))))
        (unless (gethash code seen)
          (puthash code t seen)
          (while todo
            (let ((node (pop todo)))
              (when (consp node)
                (let ((site (and (eq (car node) :call) (aref code (nth 1 node)))))
                  (when (and (vectorp site) (eq (aref site 0) 'nelisp--fx-lambda))
                    (let* ((operand (nth 1 (nth 3 node)))
                           (environment (nth 1 (nth 4 node)))
                           (form (aref code operand)))
                      (unless (and (vectorp form) (= (length form) 5)
                                   (eq (aref form 0) 'nelisp--fx-closure-template))
                        (error "Callback was not prepared at operand %s" operand))
                      (let* ((tail (aref form 3))
                             (record (gethash (cdr tail) nelisp--fx-table)))
                        (unless (vectorp record) (error "Prepared callback has no FX record"))
                        (let ((child-code (aref record 0)))
                          (push (cons (gethash child-code nelisp--fx-ir-table) child-code) work))
                        (when (and (null (aref site 5))
                                   (nelisp--fx-env-ok-p (aref record 8)))
                          ;; Allocate before changing a live call site.
                          ;; No allocation may expose a half-converted form
                          ;; to a compiler callback or collection hook.
                          (let ((replacement (vector 'nelisp--fx-marker-lambda nil nil nil nil nil))
                                (markers (aref record 8)))
                            (aset code operand tail)
                            (aset code environment markers)
                            (aset code (nth 1 node) replacement))))))
                  (dolist (part node) (when (consp part) (push part todo))))))))))))

(defun nemacs-runtime-dump--prepare-package-closures (fn record required)
  "Prepare all admitted callbacks in FN, retaining RECORD on rejection.
REQUIRED means the package policy selected this source over bytecode."
  (when (and (>= (aref record 1) 0)
             (not (gethash record nemacs-runtime-dump--prepared-package-closures))
             (seq-some (lambda (op)
                         (and (vectorp op) (= (length op) 6)
                              (memq (aref op 0)
                                    '(nelisp--fx-lambda nelisp--fx-marker-lambda))))
                       (aref record 0)))
    (let ((reason (nelisp-bootstrap-fx--admission fn)))
      (if reason
          (when required
            (error "Selected source %S lost callback admission: %s" (car required) reason))
        (let* ((body (nthcdr 3 fn))
               (nelisp--fx-want-ir t)
               (owner (and (nelisp--fx-env-ok-p (nth 1 fn)) (aref record 4)))
               (probe (cons 'closure (cons (nth 1 fn)
                                          (cons (nth 2 fn) (copy-sequence body)))))
               (key (nthcdr 3 probe))
               next)
          ;; Rebuild this record with its own IR, rather than applying a
          ;; probe's IR to code whose macros or templates may have changed.
          ;; Keep the function object, source body and captured cells intact.
          ;; Compile under a private key. Functions such as cl-some are
          ;; called by the compiler itself; removing their live record
          ;; would let those calls install a countdown during this compile.
          (nelisp--fx-register-fn owner probe t)
          (setq next (gethash key nelisp--fx-table))
          (if (and (vectorp next) (nemacs-runtime-dump--fx-shape-p next fn))
              (let* ((code (aref next 0))
                     (ir (gethash code nelisp--fx-ir-table)))
                (puthash body next nelisp--fx-table)
                (unless owner
                  (maphash (lambda (_ table)
                             (when (gethash key table)
                               (puthash body t table)
                               (remhash key table)))
                           nelisp--fx-anon-callees))
                ;; The dynamic IR request also covers recursively compiled
                ;; templates, including captured callbacks within callbacks.
                (nelisp-nc--prepare-closures ir code)
                (nelisp--fx-register 'nelisp--fx-marker-lambda)
                (let ((nelisp-fx-enabled nil))
                  (nemacs-runtime-dump--package-marker-templates ir code))
                (puthash next t nemacs-runtime-dump--prepared-package-closures)
                (setq record next))
            (when required
              (error "Selected source %S could not prepare callbacks (%S)"
                     (car required) (if (vectorp next) 'shape-mismatch next))))
          (remhash key nelisp--fx-table)))))
  record)

(defun nemacs-runtime-dump--warm-package-fx ()
  "Admit the source providers selected by the package bytecode policy."
  (when (and (fboundp 'nelisp--fx-register)
             (nelisp--fx-active-p))
    (let ((before (nelisp--fx-count))
          (names (and (boundp 'nelisp-bootstrap-fx-provider-names)
                      nelisp-bootstrap-fx-provider-names)))
      ;; Installers publish captured closures through computed function names.
      ;; They do not appear in the static alias graph. Admit these at bake
      ;; time too, so their first runtime call does not use the tree evaluator.
      (unless (bound-and-true-p nelisp-bootstrap-source-provider-probe)
        (mapatoms
         (lambda (name)
           (when (fboundp name)
             (let ((fn (nelisp--closure-cons (symbol-function name))))
               (when (and (eq (car-safe fn) 'closure)
                          (or (nelisp--fx-cap-names (nth 1 fn))
                              (integerp (gethash (nthcdr 3 fn) nelisp--fx-table))))
                 (push name names)))))))
      (dolist (name names)
        (let* ((definition (and (fboundp name) (symbol-function name)))
               (macro (eq (car-safe definition) 'macro))
               (fn (nelisp--closure-cons (if macro (cdr definition) definition)))
               (body (and (eq (car-safe fn) 'closure) (nthcdr 3 fn)))
               (state (and body (gethash body nelisp--fx-table))))
          ;; Source factories can share a body under different declaration
          ;; environments. Give the preferred callable its own BODY key,
          ;; preserving its identity, expressions and quoted constants.
          (when (and (vectorp state)
                     (not (nemacs-runtime-dump--fx-shape-p state fn)))
            (setcdr (cdr fn) (cons (nth 2 fn) (copy-sequence body)))
            (setq body (nthcdr 3 fn) state nil))
          (when (and body (or (null state) (integerp state) (eq state 'none)))
            ;; A dump may hold a named closure partway through its countdown.
            ;; Registration expects a vacant slot. Preserve the original
            ;; admission state if the compiler declines the body at bake time.
            (when state (remhash body nelisp--fx-table))
            (if (or macro (not (nelisp--fx-env-ok-p (nth 1 fn))))
                (nelisp--fx-register-fn nil fn t)
              (nelisp--fx-register name))
            (cond
             ((vectorp (gethash body nelisp--fx-table))
              (remhash body nelisp--fx-pending))
             (state (puthash body state nelisp--fx-table))
             (t (remhash body nelisp--fx-table)))
            (setq state (gethash body nelisp--fx-table)))
          (when (and (vectorp state) (fboundp 'nelisp-nc--prepare-warm-closures))
            (setq state (nemacs-runtime-dump--prepare-package-closures
                         fn state (and (not (bound-and-true-p nelisp-bootstrap-source-provider-probe))
                                       (memq name nelisp-bootstrap-source-provider-names))))
            (nelisp-nc--prepare-warm-closures fn state))))
      ;; The temporary mapatoms callback captures this mutable cell. Its
      ;; compiled template may survive; its enumeration input must not.
      (setq names nil)
      (when (> (nelisp--fx-count) before)
        (garbage-collect)))))

(defun nemacs-runtime-dump--fx-shape-p (head fn)
  "Whether HEAD has an ordinary or captured record for FN's actual shape."
  (let ((rows (cons head (and (>= (length head) 12) (aref head 10))))
        (env (nth 1 fn)) (args (nth 2 fn)) found)
    (while (and rows (not found))
      (let ((row (pop rows)))
        (when (and (>= (length row) 10)
                   (nelisp--fx-same-list-p args (aref row 9)))
          (if (= (aref row 2) nelisp--fx-cap-arity)
              (let ((a env) (b (aref row 8)) (ok t))
                (while (and ok (consp a) (consp b))
                  (let ((x (pop a)) (y (pop b)))
                    (setq ok (if (consp y) (and (consp x) (eq (car x) (car y)))
                               (eq x y)))))
                (setq found (and ok (nelisp--fx-same-list-p a b))))
            (setq found (nelisp--fx-same-list-p env (aref row 8)))))))
    found))

;; GNU built without a window system binds none of these, and term/*-win.el
;; test `fboundp' on some of them to refuse to load.  A batch or terminal
;; session starts without them; the GUI puts them back before it uses them.
(defconst nemacs-window-system-functions
  '(pgtk-backend-display-class pgtk-disown-selection-internal
    pgtk-display-monitor-attributes-list pgtk-drop-finish pgtk-font-name
    pgtk-frame-edges pgtk-frame-geometry pgtk-frame-restack
    pgtk-get-page-setup pgtk-get-selection-internal
    pgtk-mouse-absolute-pixel-position pgtk-own-selection-internal
    pgtk-page-setup-dialog pgtk-print-frames-dialog pgtk-register-dnd-targets
    pgtk-selection-exists-p pgtk-selection-owner-p
    pgtk-set-monitor-scale-factor pgtk-set-mouse-absolute-pixel-position
    pgtk-set-resource pgtk-update-drop-status pgtk-use-im-context
    x-close-connection x-complement-fontset-spec x-compose-font-name
    x-create-frame x-decompose-font-name x-display-backing-store
    x-display-color-cells x-display-grayscale-p x-display-list
    x-display-mm-height x-display-mm-width x-display-pixel-height
    x-display-pixel-width x-display-planes x-display-save-under
    x-display-screens x-display-visual-class x-export-frames x-family-fonts
    x-file-dialog x-frame-edges x-frame-geometry x-get-resource x-gtk-debug
    x-gtk-launch-uri x-handle-args x-handle-display x-handle-geometry
    x-handle-iconic x-handle-initial-switch x-handle-name-switch
    x-handle-numeric-switch x-handle-switch x-handle-xrm-switch x-hide-tip
    x-list-fonts x-menu-bar-open-internal x-must-resolve-font-name
    x-open-connection x-parse-geometry x-select-font x-server-max-request-size
    x-setup-function-keys x-show-tip xw-color-defined-p xw-color-values
    xw-defined-colors xw-display-color-p))

(defconst nemacs-window-system-variables
  '(haiku-use-system-tooltips pgtk-lost-selection-functions
    pgtk-selection-alias-alist pgtk-selection-timeout
    pgtk-sent-selection-functions pgtk-sent-selection-hooks
    pgtk-use-im-context-on-new-connection pgtk-wait-for-event-timeout
    x-allow-focus-stealing x-alt-keysym x-alternatives-map
    x-auto-preserve-selections x-bitmap-file-path x-color-cache-bucket-size
    x-colors x-command-line-resources x-ctrl-keysym x-cursor-fore-pixel
    x-detect-server-trust x-display-name x-dnd-disable-motif-drag
    x-dnd-disable-motif-protocol x-dnd-fix-motif-leave x-dnd-movement-function
    x-dnd-native-test-function x-dnd-preserve-selection-data
    x-dnd-targets-list x-dnd-unsupported-drop-function
    x-dnd-use-unsupported-drop x-dnd-wheel-function x-fast-protocol-requests
    x-fast-selection-list x-font-name-charset-alist
    x-frame-normalize-before-maximize x-gtk-file-dialog-help-text
    x-gtk-resize-child-frames x-gtk-show-hidden-files x-gtk-use-native-input
    x-gtk-use-old-file-dialog x-gtk-use-system-tooltips x-gtk-use-window-move
    x-hourglass-pointer-shape x-hyper-keysym x-input-coding-function
    x-input-coding-system x-input-grab-touch-events x-lax-frame-positioning
    x-lost-selection-functions x-max-tooltip-size x-meta-keysym
    x-mode-pointer-shape x-mouse-click-focus-ignore-position
    x-mouse-click-focus-ignore-time x-no-window-manager
    x-nontext-pointer-shape x-pixel-size-width-font-regexp x-pointer-shape
    x-quit-keysym x-resource-class x-resource-name x-scroll-event-delta-factor
    x-select-enable-clipboard-manager x-selection-alias-alist
    x-selection-timeout x-sensitive-text-pointer-shape
    x-sent-selection-functions x-session-id x-session-previous-id
    x-set-frame-visibility-more-laxly x-stretch-cursor x-super-keysym
    x-toolkit-scroll-bars x-treat-local-requests-remotely
    x-underline-at-descent-line x-use-fast-mouse-position
    x-use-underline-position-properties x-wait-for-event-timeout
    x-window-bottom-edge-cursor x-window-bottom-left-corner-cursor
    x-window-bottom-right-corner-cursor x-window-horizontal-drag-cursor
    x-window-left-edge-cursor x-window-right-edge-cursor
    x-window-top-edge-cursor x-window-top-left-corner-cursor
    x-window-top-right-corner-cursor x-window-vertical-drag-cursor))

(defvar nemacs-window-system--saved nil
  "The bindings `nemacs-window-system-names-hide' removed.")

(defun nemacs-window-system-names-hide ()
  "Unbind the window-system names and remember their bindings."
  (dolist (name nemacs-window-system-functions)
    (when (fboundp name)
      (push (list 'fset name (symbol-function name)) nemacs-window-system--saved)
      (fmakunbound name)))
  (dolist (name nemacs-window-system-variables)
    (when (boundp name)
      (push (list 'set name (default-value name)) nemacs-window-system--saved)
      (makunbound name))))

(defun nemacs-window-system-names-restore ()
  "Put back the bindings `nemacs-window-system-names-hide' removed.
A name bound again since then keeps its newer binding."
  (pcase-dolist (`(,kind ,name ,value) nemacs-window-system--saved)
    (if (eq kind 'fset)
        (unless (fboundp name) (fset name value))
      (unless (boundp name) (set-default name value))))
  (setq nemacs-window-system--saved nil))


(defun nemacs-runtime-dump-reinit-prepare (root)
  "Byte-compile runtime helpers and record the load path for ROOT."
  ;; GNU -Q frames have no `tabs' parameter until the tab bar is used, but
  ;; preloading leaves one in the initial frame.
  (dolist (frame (bound-and-true-p emacs-frame--runtime-registry))
    (let ((cell (assq 'parameters frame)))
      (when cell
        (setcdr cell (assq-delete-all 'tabs (cdr cell))))))
  ;; GNU loadup.el dumps `comp-subr-arities-h' already filled.
  (when (fboundp 'emacs-cc-comp-2--snapshot-subr-arities)
    (emacs-cc-comp-2--snapshot-subr-arities))
  ;; Dynamic writes also probe this registry for unwatched symbols. Keep
  ;; headroom across changes in the dump's intern layout. Grow only while
  ;; baking: the runtime store path and watcher lists remain unchanged.
  (when (and (boundp 'emacs-parity-misc--variable-watchers)
             (< (hash-table-size emacs-parity-misc--variable-watchers) 256))
    (let ((table (make-hash-table :test 'eq :size 256)))
      (maphash (lambda (key value) (puthash key value table))
               emacs-parity-misc--variable-watchers)
      (setq emacs-parity-misc--variable-watchers table)))
  (require 'bytecomp)
  (unless (fboundp 'nelisp-bootstrap-fx--admission)
    (load (expand-file-name "tools/ai/bootstrap-fx-admission.el" root) nil t t))
  (let ((pin-file (expand-file-name "tools/ai/compall-baked-pin.txt" root))
        (had-log (get-buffer byte-compile-log-buffer))
        (pinned nil)
        (kept nil))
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
    ;; Custom declarations repeatedly call these helpers during init. Compile
    ;; their existing providers before dumping the runtime.
    ;; Compiling a caller also compiles a `defsubst' that it inlines.  A pinned
    ;; one must stay a source closure for its native row: put it back below.
    (dolist (name pinned)
      (let ((symbol (intern-soft name)))
        (when (and symbol (fboundp symbol)
                   (eq (type-of (symbol-function symbol)) (quote interpreted-function)))
          (push (cons symbol (symbol-function symbol)) kept))))
    ;; tools/ai/dump-bytecode-functions.txt names the functions which have no
    ;; native row and would run interpreted.
    (dolist (name (append
                   (let (names)
                     (dolist (line (split-string
                                    (rdf (expand-file-name "tools/ai/dump-bytecode-functions.txt" root))
                                    "\n" t))
                       (unless (eq (aref line 0) ?#) (push (intern line) names)))
                     names)
                   '(set-default-toplevel-value
                    custom-add-to-group
                    custom-handle-keyword
                    custom-initialize-reset
                    nemacs-runtime-dump-reinit--standard-search-p
                    nemacs-runtime-dump-reinit--normalize-path
                    nemacs-runtime-dump-reinit--relocate
                    nemacs-runtime-dump-reinit--relocate-tree
                    nemacs-runtime-dump-reinit--relocate-load-path
                    nemacs-runtime-dump-reinit--package-path
                    nemacs-runtime-dump-reinit--save-doc-path
                    nemacs-runtime-dump-reinit--finish-path-state
                    nemacs-runtime-dump-reinit--package-paths
                    nemacs-runtime-dump-reinit
                    ;; One request on a kept connection: the send and wait
                    ;; layers of network processes and the buffer wrappers
                    ;; their filter goes through.  Compiled, a request takes
                    ;; about a third less time.
                    emacs-process-events--reap-children
                    emacs-process-events--all-fds
                    emacs-process-events-dispatch-pending
                    emacs-process--native-live-processes
                    emacs-process-dispatch-pending
                    emacs-process--network-process-p
                    emacs-process--event-process-p
                    emacs-process--native-process-p
                    emacs-process--fallback-process-p
                    emacs-process-processp
                    process-send-string
                    process-status
                    process-buffer
                    erase-buffer
                    emacs-buffer--ext-base-buffer
                    emacs-buffer-builtins--indirect-family
                    emacs-buffer--ensure-text-property-ext
                    emacs-buffer--native-buffer-p
                    emacs-buffer-builtins--whole-buffer-size
                    emacs-buffer--native-property-owner
                    emacs-buffer--native-property-state
                    emacs-buffer-builtins--share-text
                    emacs-buffer-builtins--share-current-text
                    emacs-buffer--increment-ext-modified-tick
                    emacs-buffer--native-property-text-commit
                    emacs-buffer-builtins--indirect-edit
                    emacs-buffer-builtins--run-edit
                    emacs-buffer-builtins--change-edit
                    emacs-buffer-builtins--restore-restriction-state
                    emacs-buffer-builtins--save-restriction-state
                    emacs-buffer-builtins--native-nelisp-insert-before-markers
                    emacs-buffer-builtins--insert-before-markers-next
                    emacs-buffer-builtins--insertion-recording
                    emacs-buffer-builtins--public-insert-args
                    emacs-buffer-builtins--public-insert-before-markers
                    emacs-buffer-builtins--insert-before-markers-wrapper
                    emacs-buffer-builtins--native-nelisp-erase-buffer
                    emacs-buffer--native-erase-around-advice
                    emacs-buffer-builtins--unshared-erase-buffer
                    emacs-buffer-builtins--peer-points
                    emacs-buffer-builtins--erase-buffer-next
                    emacs-buffer-builtins--verify-read-only-text
                    emacs-buffer-builtins--barf-if-buffer-read-only
                    )))
      (let* ((fn (symbol-function name))
             (body (and (fboundp 'nelisp--closure-cons)
                        (nthcdr 3 (nelisp--closure-cons fn))))
             (record (and body (boundp 'nelisp--fx-table)
                          (gethash body nelisp--fx-table))))
        (unless (or (null fn) (member (symbol-name name) pinned)
                    (and (vectorp record) (<= (aref record 1) -16))
                    (subrp fn) (byte-code-function-p fn)
                    (and (eq (car-safe fn) 'macro) (byte-code-function-p (cdr fn))))
          ;; `byte-compile' answers (macro . CODE) for the name of a macro.
          (unless (let ((code (byte-compile name)))
                    (byte-code-function-p
                     (if (eq (car-safe code) 'macro) (cdr code) code)))
            (error "Failed to byte-compile runtime startup function %S" name))
          ;; Dired batches properties only while its captured providers are
          ;; unchanged. Preserve that test across our own compilation, but
          ;; keep an older mismatch (for example advice) intact.
          (dolist (table '(emacs-dired-listing--file-functions
                           emacs-dired-listing--dired-functions))
            (when (boundp table)
              (let ((entry (assq name (symbol-value table))))
                (when (and entry (eq (cdr entry) fn))
                  (setcdr entry (symbol-function name)))))))))
    ;; The native text entries (`nl_fl_w') keep the definitions they replaced
    ;; in `nelisp--fl-state' and apply them to what they decline.  No compile
    ;; by name can reach those closures, and the name's FXIR row now belongs to
    ;; the native entry, so compile them here.
    (when (and (boundp 'nelisp--fl-state) nelisp--fl-state)
      (let ((slot 25))
        (dolist (name emacs-cc-z-textentry-1--names)
          (let ((old (aref nelisp--fl-state slot)))
            (when (and (eq (type-of old) 'interpreted-function)
                       (not (member (symbol-name name) pinned)))
              (let ((code (byte-compile old)))
                (unless (byte-code-function-p code)
                  (error "Failed to byte-compile the replaced definition of %S"
                         name))
                (aset nelisp--fl-state slot code))))
          (setq slot (1+ slot)))))
    (dolist (cell kept)
      (when (byte-code-function-p (symbol-function (car cell)))
        (fset (car cell) (cdr cell))))
    ;; The byte compiler creates a log buffer even for a successful bake.
    ;; Drop its directory binding before killing it so that cold file tests
    ;; do not have to walk an extra buffer-local cell.
    (unless had-log
      (let ((log (get-buffer byte-compile-log-buffer)))
        (when log
          (with-current-buffer log (kill-local-variable 'default-directory))
          (kill-buffer log)))))
  (nemacs-runtime-image-preload--install-bytecomp-rows root '(autoloadp))
  (nemacs-runtime-dump--warm-batch-fx)
  (nemacs-runtime-dump--warm-package-fx)
  ;; Late registrations can reuse the decoded row text after restore.
  (when (and (boundp 'nelisp-nc--table) (fboundp 'nelisp-nc--unpack-table))
    (nelisp-nc--unpack-table))
  ;; Bootstrap may publish a compiled case table reader after the prelude.
  (setq nelisp--compare-case-table-owner (symbol-function 'current-case-table)
        nelisp--compare-case-cache nil)
  ;; Japanese width setup scans these code ranges on first use. Prepare
  ;; them from the existing encoders while the dump is being built. The
  ;; width tables themselves still use the process's current settings.
  (dolist (spec (nthcdr 2 (assq 'ja_JP cjk-char-width-table-list)))
    (dolist (range (cdr spec))
      (emacs-cc-charset--prepare-width-scan
       (car spec) (car range) (cdr range))))
  ;; The build's own compilations left their variables here.  GNU starts with
  ;; none, and the optimizer searches the first list for every `let'.
  (when (boundp 'byte-optimize--dynamic-vars)
    (set 'byte-optimize--dynamic-vars nil))
  (when (boundp 'byte-compile--seen-defvars)
    (set 'byte-compile--seen-defvars nil))
  ;; Every file read asks `auto-coding-alist'.  Keep its compiled regexps in
  ;; the dump: the first read would spend 7 million instructions on them.
  (when (fboundp 'auto-coding-alist-lookup)
    (auto-coding-alist-lookup "/nelisp"))
  (nemacs-runtime-dump-reinit--record-load-path root)
  ;; A vendored library that the bundle compiled into its own directory is
  ;; still that library.  GNU records the installed file name, and
  ;; `require-with-check' compares it with what `load-path' finds now.
  (dolist (history (list load-history
                         (and (boundp 'nelisp--lh-parked) nelisp--lh-parked)))
    (dolist (entry history)
      (when (and (stringp (car entry))
                 ;; An earlier stage may already have made it tree-relative.
                 (string-match "\\(\\`\\|/\\)build/[^/]+\\.el\\.bytecode/vendor/"
                               (car entry))
                 ;; Only GNU's core ELPA libraries, which packages load with
                 ;; `require-with-check'.  Other entries must keep naming the
                 ;; compiled file, which `load' can open again.
                 (string-match-p
                  "/\\(xref\\|project\\|eldoc\\|seq\\|flymake\\|jsonrpc\\|external-completion\\)\\.elc?\\'"
                  (car entry)))
        (setcar entry (replace-match "\\1vendor/" t nil (car entry))))))
  (nemacs-runtime-dump-reinit--package-paths (file-name-as-directory root) t)
  (setq load-path
        (mapcar (lambda (path)
                  (cond
                   ((and (stringp path)
                         (string-prefix-p (file-name-as-directory root) path))
                    (file-relative-name path root))
                   ((and (stringp path)
                         (string-match nemacs-runtime-dump-reinit--path-pattern path)
                         (file-directory-p (expand-file-name (match-string 2 path) root)))
                    (match-string 2 path))
                   (t path)))
                load-path))
  (setq nemacs-runtime-dump-reinit--local-path nil
        nemacs-runtime-dump-reinit--path-matches nil)
  (prog1 nil
    ;; Startup puts *scratch* in `lisp-interaction-mode', and the first
    ;; activation sets the parents of the Lisp syntax tables.  Do it here:
    ;; a char table written after the warm-up below makes its entry stale
    ;; and the first fontification maps the syntax table again.
    (when (fboundp 'lisp-interaction-mode)
      (with-temp-buffer (delay-mode-hooks (lisp-interaction-mode))))
    (when (and (boundp 'text-mode-syntax-table)
               (fboundp 'nelisp--char-table-epoch)
               (fboundp 'emacs-font-lock-builtins--no-syntax-delimiters-p))
      (let ((safe (emacs-font-lock-builtins--no-syntax-delimiters-p
                   text-mode-syntax-table)))
        ;; The Lisp epoch is saved in the dump. The native epoch starts
        ;; at zero in a fresh reader and invalidates this entry on writes.
        (setq emacs-font-lock-builtins--syntax-delimiter-cache
              (cons text-mode-syntax-table
                    (cons nelisp--chartab-lisp-epoch safe)))))
    ;; A's final warmups can leave successful-compile scratch state set.
    ;; Finish its retry transaction before freezing the image: otherwise a
    ;; user's first .elc definition incorrectly takes the public fset path.
    (when (fboundp 'nelisp--fx-retry-errored)
      (nelisp--fx-retry-errored)))
  (nemacs-window-system-names-hide))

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

;; vmloop1: mark every byte-code object reachable from a symbol as prepared (header bit 7)
;; before the dump is written, so the dumped image keeps the checker's verdict.  Runs once, at
;; bake time (loading this file), never per boot.  Objects the checker rejects stay unmarked.
(when (fboundp 'nelisp--byte-code-prepare)
  (let ((seen (make-hash-table :test 'eq)) (stack nil) (ok 0) (bad 0))
    (cl-flet ((push-obj (o)
                (when (and o (not (symbolp o)) (not (numberp o)) (not (stringp o))
                           (not (gethash o seen)))
                  (puthash o t seen) (push o stack))))
      (mapatoms (lambda (s)
                  (when (boundp s) (push-obj (symbol-value s)))
                  (when (fboundp s) (push-obj (symbol-function s)))
                  (push-obj (symbol-plist s))))
      (while stack
        (let ((o (pop stack)))
          (cond ((byte-code-function-p o)
                 (if (eq (nelisp--byte-code-prepare o) 1) (setq ok (1+ ok)) (setq bad (1+ bad)))
                 (push-obj (aref o 2)) (push-obj (aref o 0)))
                ((consp o) (push-obj (car o)) (push-obj (cdr o)))
                ((vectorp o) (dotimes (i (length o)) (push-obj (aref o i))))
                ((hash-table-p o) (maphash (lambda (k v) (push-obj k) (push-obj v)) o))
                ((recordp o) (dotimes (i (length o)) (push-obj (aref o i))))))))
    (message "vmloop1: prepared %d byte-code objects, %d rejected" ok bad)))

(provide 'nemacs-runtime-dump-reinit)

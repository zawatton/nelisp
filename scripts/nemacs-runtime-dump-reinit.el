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
  t)

(defconst nemacs-runtime-dump--required-fx-names
  '(nl-ffi-memory--map nl-ffi-memory--supported-p nl-ffi-memory--unmap
    nl-ffi-memory-allocate nl-ffi-memory-release)
  "Previous-pin FX providers required in every normal runtime dump.
The r147 external-memory cohort must not depend on incidental loader calls.")

(defconst nemacs-runtime-dump--batch-fx-names
  '(emacs-keymap-use-local-map setq-local
    cl-delete help-function-arglist rx--generate-alt
    rx--parse-any rx--string-to-intervals rx--condense-intervals
    rx--reduce-to-char-alt rx--char-alt-union rx--interval-set-union
    ;; Bodies from the public package init census on r92.
    advice--add-function advice--copy advice--make advice--normalize
    advice--normalize-place advice--tweak cl--generic-build-combined-method
    cl--generic-isnot-nnm-p cl--generic-lambda cl--generic-method-qualifiers
    cl--generic-options--inliner cl--slot-descriptor-props--inliner
    cl--struct-class-children-sym cl--struct-class-parents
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
    emacs-cc-coding-3--japanese-spec emacs-cc-coding-4--attrs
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

(defun nemacs-runtime-dump-reinit-prepare (root)
  "Byte-compile runtime helpers and record the load path for ROOT."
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
    ;; Custom declarations repeatedly call these helpers during init. Compile
    ;; their existing providers before dumping the runtime.
    (dolist (name '(set-default-toplevel-value
                    custom-add-to-group
                    custom-handle-keyword
                    custom-initialize-reset
                    nemacs-runtime-dump-reinit--standard-search-p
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
                    (subrp fn) (byte-code-function-p fn))
          (unless (byte-code-function-p (byte-compile name))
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
    ;; The byte compiler creates a log buffer even for a successful bake.
    ;; Drop its directory binding before killing it so that cold file tests
    ;; do not have to walk an extra buffer-local cell.
    (unless had-log
      (let ((log (get-buffer byte-compile-log-buffer)))
        (when log
          (with-current-buffer log (kill-local-variable 'default-directory))
          (kill-buffer log)))))
  (nemacs-runtime-dump--warm-batch-fx)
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
  (prog1 (nemacs-runtime-dump-reinit--record-load-path root)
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
      (nelisp--fx-retry-errored))))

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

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

(defvar nemacs-runtime-dump-reinit--bake-root nil
  "Absolute directory prefix of the tree in which the dump was baked.")

(defvar nemacs-runtime-dump-reinit--lisp-subdirectories nil
  "Relative directories from the baked `load-path' that existed at bake time.")

(defconst nemacs-runtime-dump-reinit--tree-variables
  '(source-directory data-directory doc-directory lisp-directory exec-directory
    charset-map-path image-load-path widget-image-directory tutorial-directory
    nelisp-emacs-vendor-root nelisp-bootstrap-bytecode-directory
    emacs-foundation--load-directory emacs-stub--load-directory
    nelisp-standalone--backquote-file nemacs-runtime-image-preload--script-directory
    nelisp--file-name-clean-absolute)
  "Variables whose values can hold Lisp or data paths into the bake tree.")

(defun nemacs-runtime-dump-reinit--relocate (path old new)
  "Replace the directory prefix OLD with NEW in PATH."
  (cond
   ((not (stringp path)) path)
   ((string-prefix-p old path) (concat new (substring path (length old))))
   ((equal path (directory-file-name old)) (directory-file-name new))
   (t path)))

(defun nemacs-runtime-dump-reinit--invocation-root ()
  "Return the tree above `invocation-directory' if its Lisp layout matches."
  (when (and (boundp 'invocation-directory) (stringp invocation-directory)
             nemacs-runtime-dump-reinit--lisp-subdirectories)
    (let ((root (file-name-directory
                 (directory-file-name (expand-file-name invocation-directory)))))
      (when root
        (or (and (equal root nemacs-runtime-dump-reinit--bake-root) root)
            (catch 'missing
              (dolist (dir nemacs-runtime-dump-reinit--lisp-subdirectories)
                (unless (file-directory-p (concat root dir))
                  (throw 'missing nil)))
              root))))))

(defun nemacs-runtime-dump-reinit--relocate-tree ()
  "Rebase the dump's Lisp and data paths for this process.
NELISP_HOME takes precedence over a matching tree above the executable.
EMACSDATA and EMACSDOC override the chosen data and documentation paths."
  (let* ((old nemacs-runtime-dump-reinit--bake-root)
         (home (getenv "NELISP_HOME"))
         (new (and old
                   (or (and home (> (length home) 0) (file-directory-p home)
                            (file-name-as-directory (expand-file-name home)))
                       (nemacs-runtime-dump-reinit--invocation-root)))))
    (when (and new (not (equal new old)))
      (let ((relocate (lambda (path)
                        (nemacs-runtime-dump-reinit--relocate path old new))))
        (setq load-path (mapcar relocate load-path))
        (dolist (var nemacs-runtime-dump-reinit--tree-variables)
          (when (boundp var)
            (let ((value (default-value var)))
              (set-default var (if (and (consp value) (proper-list-p value))
                                   (mapcar relocate value)
                                 (funcall relocate value)))))))))
  (let ((data (getenv "EMACSDATA")) (doc (getenv "EMACSDOC")))
    (when (and data (> (length data) 0))
      (setq data-directory (file-name-as-directory data)))
    (when (and doc (> (length doc) 0) (boundp 'doc-directory))
      (setq doc-directory (file-name-as-directory doc)))))

(defun nemacs-runtime-dump-reinit ()
  "Re-initialize per-process state that a saved heap froze.
This includes the random seed (a string argument reseeds this runtime) and
the evaluator's variable-watcher fast-path flag, which is not restored with
the Lisp watcher registry."
  (random (concat (number-to-string (emacs-pid)) "-"
                  (number-to-string (float-time))))
  (when (fboundp 'emacs-parity-misc--watcher-flag)
    (emacs-parity-misc--watcher-flag))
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
  t)

(defconst nemacs-runtime-dump--batch-fx-names
  '(cl-delete help-function-arglist rx--generate-alt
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
    emacs-cc-coding-4--attr window-parameter)
  "Dump-resident first-call compiles traced on public batch workloads.
The sample loads cl-lib, rx, help, files, cl-extra, help-fns, find-func
and tabulated-list, then exercises list deletion, argument help and rx
character alternatives.  The init profile adds original dumped bodies
seen during public Org, Evil, Magit Section, Transient, CC Mode, Python,
Tramp, Flycheck and Eat loads.")

(defun nemacs-runtime-dump--warm-batch-fx ()
  "Prepare and retain the batch profile's FX records in this image."
  (when (and (fboundp 'nelisp--fx-register)
             (nelisp--fx-active-p))
    (let ((before (nelisp--fx-count)))
      (dolist (name nemacs-runtime-dump--batch-fx-names)
        (let* ((fn (and (fboundp name)
                        (nelisp--closure-cons (symbol-function name))))
               (body (and (eq (car-safe fn) 'closure) (nthcdr 3 fn)))
               (state (and body (gethash body nelisp--fx-table))))
          (when (and body (or (null state) (integerp state)))
            ;; A dump may hold a named closure partway through its countdown.
            ;; Registration expects a vacant slot. Preserve the original
            ;; admission state if the compiler declines the body at bake time.
            (when state (remhash body nelisp--fx-table))
            (nelisp--fx-register name)
            (cond
             ((vectorp (gethash body nelisp--fx-table))
              (remhash body nelisp--fx-pending))
             (state (puthash body state nelisp--fx-table))
             (t (remhash body nelisp--fx-table)))
            (setq state (gethash body nelisp--fx-table)))
          (when (and (vectorp state) (fboundp 'nelisp-nc--prepare-warm-closures))
            (nelisp-nc--prepare-warm-closures fn state))))
      (when (> (nelisp--fx-count) before)
        (garbage-collect)))))

(defun nemacs-runtime-dump-reinit-prepare (root)
  "Byte-compile runtime helpers and record the load path for ROOT."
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
                    nemacs-runtime-dump-reinit--invocation-root
                    nemacs-runtime-dump-reinit--relocate
                    nemacs-runtime-dump-reinit--relocate-tree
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
  (nemacs-runtime-dump--warm-batch-fx)
  (nemacs-runtime-dump-reinit--record-load-path root))

(defun nemacs-runtime-dump-reinit--record-load-path (root)
  "Record ROOT and the Lisp directories an inferred installation must have."
  (let ((prefix (file-name-as-directory (expand-file-name root)))
        (directories nil))
    (dolist (entry load-path)
      (when (and (stringp entry) (string-prefix-p prefix entry)
                 (file-directory-p entry))
        (push (substring entry (length prefix)) directories)))
    (setq nemacs-runtime-dump-reinit--bake-root prefix
          nemacs-runtime-dump-reinit--lisp-subdirectories (nreverse directories))))

(provide 'nemacs-runtime-dump-reinit)

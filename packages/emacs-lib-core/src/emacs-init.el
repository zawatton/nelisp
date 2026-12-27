;;; emacs-init.el --- nelisp-emacs Layer 2 loader  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Application/bootstrap loader for the Layer 2 Emacs C-core ports.
;; Library consumers should prefer `(require 'nelisp-emacs)'; this file
;; owns vendor load-path setup and app-facing lazy feature loaders.
;;
;; Each ported file is idempotent under regular Emacs (= each definition
;; is gated on `unless (fboundp ...)') so this loader is safe to evaluate
;; even under a host Emacs that already provides the C-core originals.

;;; Code:

;; Doc 51 Phase 3-A' — wire the vendored Emacs lisp/ tree into
;; load-path so upstream Emacs Lisp sources are available after the
;; local Layer-2 shims/bridges.  v2 standalone NeLisp must let `src/'
;; win for compatibility shims such as `cl-lib' and `keymap'; vendored
;; upstream fills the long tail only after those local overrides.
;; Keep host Emacs untouched; standalone derives the vendor root from this
;; file when callers do not seed it explicitly.
(defconst emacs-init--vendor-load-path-subdirs
  ;; GNU 31.1 lisp/subdirs.el, in its order.
  '("" "vc" "use-package" "url" "textmodes" "progmodes" "play" "org" "nxml"
    "net" "mh-e" "mail" "leim" "language" "international" "image" "gnus"
    "eshell" "erc" "emulation" "emacs-lisp" "cedet" "calendar" "calc"
    "obsolete")
  "Standard vendor `lisp/' subdirectories appended to `load-path'.")

(defun emacs-init--standalone-runtime-p ()
  "Return non-nil when `emacs-init' is running on standalone NeLisp."
  (or (not (boundp 'emacs-version))
      (fboundp 'nl-write-file)
      (fboundp 'nl-syscall-write-file)
      (fboundp 'nelisp--eval-source-string)))

(defun emacs-init--derived-vendor-root ()
  "Return the repo-local vendor root derived from this file, or nil."
  (let ((here (or (and (boundp 'load-file-name) load-file-name)
                  (and (boundp 'buffer-file-name) buffer-file-name))))
    (when here
      (require 'nelisp-emacs-vendor)
      (nelisp-emacs-vendor--find-root (file-name-directory here)))))

(defun emacs-init--add-gnu-cedet-load-path ()
  "Add GNU_SRC's CEDET directory when the runtime vendor lacks it."
  (let* ((gnu-src (getenv "GNU_SRC"))
         (directory (and (stringp gnu-src)
                         (expand-file-name "lisp/cedet" gnu-src))))
    (when (and directory (file-directory-p directory)
               (not (member directory load-path)))
      (setq load-path (append load-path (list directory))))))

(when (emacs-init--standalone-runtime-p)
  (unless (boundp 'load-path)
    (defvar load-path nil))
  (unless (and (boundp 'nelisp-emacs-vendor-root)
               (stringp nelisp-emacs-vendor-root)
               (> (length nelisp-emacs-vendor-root) 0))
    (setq nelisp-emacs-vendor-root (emacs-init--derived-vendor-root)))
  (let ((root (and (stringp nelisp-emacs-vendor-root)
                   (expand-file-name "emacs-lisp" nelisp-emacs-vendor-root))))
    (when root
      (dolist (sub emacs-init--vendor-load-path-subdirs)
        (let ((path (if (= (length sub) 0)
                        root
                      (expand-file-name sub root))))
          (when (and (file-directory-p path)
                     (not (member path load-path)))
            (setq load-path (append load-path (list path)))))))))
  (emacs-init--add-gnu-cedet-load-path)

;; Doc 33 item 224 -- lean `org-modules' default (drop `ol-gnus').
;; Doc 33 item 234 -- also drop `ol-bibtex' while its optional module
;; loader path still segfaults under cold image activation.
;;
;; If real vendored `org/org.el' is ever loaded on top of this bootstrap
;; (e.g. a full-Org-compat proof harness that appends the vendor Org file
;; chain after this file), invoking its real `(org-mode)' body calls
;; `org-load-modules-maybe', which `require's every member of the
;; `org-modules' defcustom.  Item 223 root-caused this to a dev/nelisp GC
;; root-coverage crash (fixed upstream by the STACK_TOP-after-cold-load-
;; grow fix); after that fix `(org-mode)' no longer crashes, but
;; `(require 'ol-gnus)' alone still does not terminate in practical time:
;; `ol-gnus.el' transitively requires the real vendored Gnus package
;; (106 files, 120,283 lines) and this interpreter has no macroexpansion
;; cache, so it walks that source at a sustained ~240 MB/s with no
;; inflection point observed in a multi-GB probe window (see
;; dev/nelisp's FINDINGS.md, "root-cause (org-mode) practical hang to
;; require'ing real Gnus", 2026-07-04).  The other 10 default
;; `org-modules' members either have no real dependency in this vendor
;; tree or a single small file, and load in well under a second each.
;;
;; `org.el' declares `org-modules' via `defcustom', and `defcustom' (like
;; `defvar') only sets the *default* value when the variable is not yet
;; bound -- pre-binding it here, before any vendor `org.el' loads, makes
;; that defcustom's own full 11-module default (including `ol-gnus') a
;; no-op, without editing the vendor file.  This purely changes the
;; DEFAULT this substrate ships; it does not disable `ol-gnus' for a real
;; end-user Gnus setup outside this vendor tree, and it matches the
;; experience a real user without Gnus configured would already have (a
;; fast `file-missing' skip via `org-load-modules-maybe''s own
;; `condition-case-unless-debug').  `ol-gnus' (and any other module that
;; turns out to be impractically heavy) can be added back once the
;; interpreter gains a macroexpansion cache or a bind-path allocation
;; fast path (see FINDINGS.md's remediation proposal).
(unless (boundp 'org-modules)
  (setq org-modules '(ol-doi ol-w3m ol-bbdb ol-docview
                       ol-info ol-irc ol-mhe ol-rmail ol-eww)))

;; Phase B5 (= 2026-05-09): also surface this file's own directory on
;; load-path so that the `(require 'emacs-...)' lines below resolve
;; against the bundled `src/' modules under standalone NeLisp where
;; the caller did NOT pre-load emacs-init's directory.  Without this,
;; NeLisp's permissive `require' silently provides the feature without
;; running the file body — the helper definitions never land and
;; downstream stubs (e.g. `define-error') trip with `void-function'.
(when (and (boundp 'load-file-name) load-file-name)
  (let ((dir (file-name-directory load-file-name)))
    (unless (and (boundp 'load-path) (member dir load-path))
      (setq load-path (cons dir (and (boundp 'load-path) load-path))))))

(defun emacs-init--install-vendor-function-form (form)
  "Install GNU's autoloads and command aliases in FORM when relevant."
  (pcase (car-safe form)
    ('autoload
     ;; loaddefs also contains ordinary function autoloads.  Installing
     ;; those would replace NeLisp's already loaded implementations.
     (when (nth 4 form)
       (eval form t)))
    ('define-obsolete-function-alias
     (eval form t))
    ('defalias
     ;; loaddefs also carries GNU's public command aliases.  Install a
     ;; missing/non-command public name when its target is already a command;
     ;; leave existing command definitions and non-command aliases alone.
     (let ((name (cadr form))
           (definition (caddr form)))
       (when (and (eq (car-safe name) 'quote)
                  (symbolp (cadr name))
                  (not (commandp (cadr name)))
                  (condition-case nil
                      (commandp (eval definition t))
                    (error nil)))
         (eval form t))))))

(defun emacs-init--read-vendor-command-forms (&optional visitor)
  "Read only command autoloads and function aliases in the current buffer.
Skipping other forms before reading avoids permanently interning their
unneeded symbols in the baked image's obarray.
With VISITOR, call it for each declaration and return the number visited,
without retaining the declaration forms for the duration of the scan."
  (require 'lisp-mode)
  (save-match-data
    (with-syntax-table lisp-data-mode-syntax-table
      (goto-char (point-min))
      (let (forms aliases (count 0))
        (while (progn (forward-comment (point-max)) (< (point) (point-max)))
          (let ((start (point))
                (autoload (looking-at "(autoload\\_>"))
                (alias (looking-at "(\\(?:defalias\\|define-obsolete-function-alias\\)\\_>")))
            (forward-sexp 1)
            (let ((end (point)))
              (if alias
                  (push start aliases)
                (when (and autoload
                           (save-excursion
                             (goto-char (1+ start))
                             (condition-case nil
                                 (progn
                                   (forward-sexp 4)
                                   (forward-comment (point-max))
                                   (and (< (point) (1- end))
                                        (read (current-buffer))))
                               (scan-error nil))))
                  (let ((form (save-excursion
                                (goto-char start)
                                (read (current-buffer)))))
                    (setq count (1+ count))
                    (if visitor (funcall visitor form) (push form forms))))))))
        ;; Inspect alias targets after publishing all command autoloads.
        ;; Do not read non-command declarations: reading alone interns their
        ;; names even when the declaration will never be installed.
        (dolist (start (nreverse aliases))
          (let ((target
                 (save-excursion
                   (goto-char (1+ start))
                   (forward-sexp 2)
                   (forward-comment (point-max))
                   (when (looking-at "#?'\\([^ \t\n()]+\\)")
                     (intern-soft (match-string-no-properties 1))))))
            (when (and target (commandp target))
              (let ((form (save-excursion
                            (goto-char start)
                            (read (current-buffer)))))
                (setq count (1+ count))
                (if visitor (funcall visitor form) (push form forms))))))
        (if visitor count (nreverse forms))))))

(defun emacs-init--load-vendor-autoloads ()
  "Install GNU autoloads and aliases from the verbatim vendor sources.
Load only function declarations from loaddefs and the preloaded subr/simple
libraries; the other generated forms depend on GNU loadup variables."
  (let ((files (delq nil (list (locate-file "loaddefs.el" load-path))))
        (aliases nil))
    (dolist (file files)
      (with-temp-buffer
        (insert-file-contents file)
        (unless (> (emacs-init--read-vendor-command-forms
                    (lambda (form)
                      (if (eq (car-safe form) 'defalias)
                          (push form aliases)
                        (emacs-init--install-vendor-function-form form))))
                   0)
          (error "No command declarations in %s" file))))
    ;; Resolve generated aliases only after their autoload targets have been
    ;; installed from the same vendor file.
    (dolist (form (nreverse aliases))
      (emacs-init--install-vendor-function-form form)))
  ;; These public names are plain aliases in GNU's preloaded subr.el.
  ;; Do not evaluate every generated `defalias' form: some replace core
  ;; operations before standalone buffer hooks are initialized.
  (dolist (pair '((backward-delete-char . delete-backward-char)
                  (customize-variable . customize-option)))
    (when (and (not (commandp (car pair))) (commandp (cdr pair)))
      (fset (car pair) (symbol-function (cdr pair))))))

(require 'nelisp-emacs)

(defconst emacs-init--internal-command-prefixes
  '("nemacs-main-" "emacs-help-" "emacs-ielm-" "emacs-vc-"
    "emacs-mode-" "emacs-comint-" "emacs-cc-" "emacs-shell-"
    "emacs-compile-")
  "Prefixes for implementation helpers that must not appear in M-x.")

(defconst emacs-init--internal-command-names
  '(emacs-imenu emacs-man emacs-man-mode emacs-occur emacs-query-replace
    emacs-query-replace-regexp emacs-redisplay-display-line-numbers-mode
    emacs-textmodes-count-matches emacs-undo-undo emacs-xref-find-definitions
    emacs-xref-pop-marker-stack nelisp-coding-jis-tables-rebuild)
  "Additional implementation helpers that must not appear in M-x.")

(defvar emacs-init--private-primitive-copies nil
  "Weak cache sharing one private primitive and its FX body across aliases.")

(defun emacs-init--noninteractive-function (implementation)
  "Copy IMPLEMENTATION without its interactive declaration or a call wrapper.
Keep bytecode, its constants, and lexical capture cells intact.  Public aliases
may still own the original interactive object."
  (cond
   ((and (fboundp 'nelisp--lisp-primitive-p)
         (nelisp--lisp-primitive-p implementation))
    ;; Keep the existing primitive identity and entry; only its Lisp
    ;; interactive declaration belongs to the public command object.
    (unless emacs-init--private-primitive-copies
      (setq emacs-init--private-primitive-copies
            (make-hash-table :test 'eq :weakness 'key)))
    (or (gethash implementation emacs-init--private-primitive-copies)
        (let* ((cell (nelisp--closure-cons implementation)) body)
          (dolist (form (nthcdr 3 cell))
            (unless (eq (car-safe form) 'interactive) (push form body)))
          (puthash implementation
                   (nelisp--make-lisp-primitive
                    (nelisp--closure-make
                     (cons 'closure (cons (nth 1 cell)
                                          (cons (nth 2 cell) (nreverse body)))))
                    (nelisp--lisp-primitive-name implementation))
                   emacs-init--private-primitive-copies))))
   ((byte-code-function-p implementation)
    (make-byte-code (aref implementation 0) (aref implementation 1)
                    (aref implementation 2) (aref implementation 3)
                    (and (> (length implementation) 4)
                         (aref implementation 4))))
   ((and (fboundp 'nelisp--closure-cons)
         (not (subrp implementation))
         (nelisp--closure-p implementation))
    (let* ((cell (nelisp--closure-cons implementation))
           (forms (nthcdr 3 cell)) body)
      (dolist (form forms)
        (unless (eq (car-safe form) 'interactive)
          (push form body)))
      (nelisp--closure-make
       (cons 'closure (cons (nth 1 cell)
                            (cons (nth 2 cell) (nreverse body)))))))
   (t (apply-partially implementation))))

(defun emacs-init--hide-internal-commands ()
  "Keep internal implementation helpers callable but out of M-x.
The GNU-named commands registered by `loaddefs' remain the interactive
entry points."
  (when (fboundp 'emacs-cc-search-1--scope-motion-providers)
    (emacs-cc-search-1--scope-motion-providers))
  ;; Let completion filter the intern table by literal prefix.  A Lisp
  ;; callback on every symbol makes this startup pass cost proportional to
  ;; the entire loaded package vocabulary times the number of prefixes.
  (let ((completion-ignore-case nil)
        (completion-regexp-list nil)
        (symbols (copy-sequence emacs-init--internal-command-names)))
    (dolist (prefix emacs-init--internal-command-prefixes)
      (dolist (name (all-completions prefix obarray #'commandp))
        (push (intern name obarray) symbols)))
    (dolist (symbol symbols)
      (when (commandp symbol)
        (let ((implementation (symbol-function symbol)))
          ;; Preserve the provider's code and capture cells; a rest-argument
          ;; call wrapper would demote bytecode and add another invocation.
          (fset symbol (emacs-init--noninteractive-function implementation))))))
  nil)

(defun emacs-init--synchronize-command-surface (&rest _ignored)
  "Expose GNU autoloaded commands and hide NeLisp implementation helpers."
  (when (emacs-init--standalone-runtime-p)
    (emacs-init--load-vendor-autoloads)
    (emacs-init--hide-internal-commands)))

(when (emacs-init--standalone-runtime-p)
  ;; The loaddefs scan uses insert-file-contents; defer it until the core
  ;; buffer hooks are initialized by the runtime assembly.
  (emacs-init--hide-internal-commands))

(defun emacs-init-load-command-features ()
  "Install shared interactive commands for any standalone frontend.
The editing and search libraries own these commands; app assembly must not
leave XCB on a different command family than the terminal consumer."
  (when (fboundp 'nelisp--repr)
    (require 'emacs-edit-builtins)
    (require 'emacs-replace)
    (emacs-edit-install-native-command-shims))
  (emacs-init--hide-internal-commands)
  t)

(defun emacs-init-load-tui-core-features ()
  "Load the minimal TUI runtime features needed to realise a frame.

The NeLisp driver pays source read/eval cost for every required module.
Batch startup and simple `--eval' forms do not need redisplay or the
TUI event parser, so they stay lazy until `nemacs-main' actually
realises an interactive frame.  Keep this core loader smaller than
`emacs-init-load-editor-features' so interactive startup does not pay
font-lock / mode setup before the first frame exists."
  (require 'emacs-redisplay)
  (emacs-init-load-command-features)
  (require 'emacs-tui-backend)
  ;; `emacs-tui-event' provides the byte-stream -> key event parser
  ;; that nemacs-main's event loop drains under the nelisp driver.
  ;; Avoid `locate-library' here: the standalone NeLisp reader currently
  ;; treats some file-system probes as process-stopping errors.  The
  ;; bootstrap load-path is already explicit, so a direct require is the
  ;; stable path in both host and standalone drivers.
  (require 'emacs-tui-event)
  (emacs-init--hide-internal-commands)
  t)

(defun emacs-init-load-editor-features ()
  "Load interactive editor features not needed for first TUI realisation.

This extends `emacs-init-load-tui-core-features' with mode/font-lock
support and unprefixed redisplay trigger bridges.  Callers that only
need a frame should use the core loader instead."
  (emacs-init-load-tui-core-features)
  ;; Track K (2026-05-03) — font-lock MVP.  Bridges
  ;; `font-lock-mode' / `font-lock-fontify-region' /
  ;; `font-lock-fontify-buffer' / `font-lock-add-keywords' /
  ;; `font-lock-remove-keywords' / `font-lock-set-defaults' on top
  ;; of the text-property store in `emacs-buffer.el'.  Also
  ;; registers the standard face symbols (font-lock-keyword-face
  ;; etc) via the Track F face registry.
  (require 'emacs-font-lock-builtins)
  ;; Track R (2026-05-04) — minimal syntax-table for font-lock's
  ;; string / line-comment pre-pass.  Loaded *after*
  ;; emacs-font-lock-builtins so the standard faces are defined.
  (require 'emacs-syntax-table)
  ;; Track T (2026-05-04) — emacs-lisp-mode font-lock keyword set.
  ;; Loaded *after* the syntax-table so the syntactic post-pass is
  ;; available, and *after* emacs-mode (= the hook variable exists).
  (when (locate-library "emacs-mode")
    (require 'emacs-mode))
  (require 'emacs-elisp-mode)
  ;; Track G (2026-05-03) — Doc 43 redisplay close-gate trigger
  ;; bridges.  Wires `force-mode-line-update' / `redraw-display' /
  ;; `redraw-frame' / `redisplay' to the existing
  ;; `emacs-redisplay.el' substrate via a current-handle slot.
  ;; Optional require: only loads when emacs-redisplay's deps
  ;; (= emacs-buffer / emacs-window / emacs-tui-backend) are
  ;; available; missing-feature returns nil instead of erroring out.
  (when (and (locate-library "emacs-buffer")
             (locate-library "emacs-window")
             (locate-library "emacs-tui-backend"))
    (require 'emacs-redisplay-builtins))
  (emacs-init--hide-internal-commands)
  t)

(provide 'emacs-init)

;;; emacs-init.el ends here

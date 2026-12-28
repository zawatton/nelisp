;;; emacs-parity-misc.el --- real-elisp parity shims (misc, round 2) -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; b1k13+ parity round: REAL elisp implementations (never no-op stubs) of the
;; NON-org, NON-CC-Mode void-functions the user's real init references but that
;; the runtime's simplified substrate does not yet provide.  Bodies are copied
;; from stock GNU Emacs 30.1 sources (or their MELPA `f.el' equivalents) to
;; preserve exact semantics.  Each is guarded with `unless fboundp'/`unless
;; boundp' so a package that later provides the real definition still wins.
;;
;; This file is a companion to `emacs-parity-shims.el' (round 1); it does NOT
;; re-implement anything defined there.  `org-*' and CC-Mode functions are
;; owned by other agents and are intentionally absent here.
;;
;; DEFERRED (need core/interpreter support or a whole third-party subsystem --
;; NOT stubbed here; see the report accompanying this change):
;;   `unicode-property-table-internal'  (needs C char-table / charprop data)
;;   `plz-media-type:application/json'  (plz.el media-type object, package data)
;;   `nnheader-parse-nov'               (gnus overview subsystem: mail-header
;;                                       cl-defstruct + 5 nov reader macros +
;;                                       gnus decode/message-id helpers)
;;   `make-mutex'                       (threading primitive; lock/unlock/
;;                                       with-mutex companions absent)
;;   `markdown-code-block-at-point-p'   (markdown-mode syntax machinery)
;;   `visual-line-mode' / `global-visual-line-mode'  (define-minor-mode + remap
;;                                       keymap `visual-line-mode-map')
;;   `list-keyboard-macros'             (kmacro ring + tabulated-list-mode)
;;   `kill-compilation' / `define-compilation-mode'  (compile.el subsystem)
;;   `comment-indent' / `comment-kill' / `comment-set-column' /
;;   `comment-indent-new-line'          (newcomment.el subsystem)
;;   `diff-goto-source' / `ediff-merge-files' / `eldoc-print-current-symbol-info'
;;   `defined-colors'                   (tty/x color subsystem)
;;   `if--setter'                       (unknown provenance; cannot source real
;;                                       semantics)
;; `add-variable-watcher' / `remove-variable-watcher' / `get-variable-watchers'
;; (T62 + T63) are provided below by a Lisp registry and dispatcher.
;; Standalone evaluator hooks notify before semantic writes and dynamic
;; binding changes; buffer-local providers supply WHERE. See the definitions
;; below for recursion suppression and callback error behavior.
;;
;;; Code:

;;;; --- tiny shared dependencies --------------------------------------

(unless (fboundp 'purecopy) (defalias 'purecopy 'identity))

;;;; --- load-order keymap variables -----------------------------------

;; The headless bootstrap has no menu-bar/text-mode loader at this point, while
;; diff-hl and consult read these stock variables during their require chains.
;; An empty sparse map is the genuine safe pre-load value; the guarded forms
;; let a later vendor definition replace it without shadowing an existing map.
(unless (boundp 'menu-bar-edit-menu)
  (defvar menu-bar-edit-menu (make-sparse-keymap)
    "Edit menu keymap, initialized before the menu-bar package loads."))
(unless (boundp 'text-mode-map)
  (defvar text-mode-map (make-sparse-keymap)
    "Base keymap inherited by text modes, initialized before text-mode loads."))

;;;; --- vc: vc-find-root / vc-git-root / vc-hg-root (vc-hooks/*.el) ----
;; GNU's two-column autoload installs these prefix keys before the
;; library itself is loaded.  Seed the same keymap in the headless image.
(unless (and (boundp '2C-mode-map) (keymapp 2C-mode-map))
  (defvar 2C-mode-map (make-sparse-keymap)
    "Keymap for commands that start two-column editing."))
(when (fboundp 'define-key)
  (dolist (entry '(("2" . 2C-two-columns)
                   ("<f2>" . 2C-two-columns)
                   ("b" . 2C-associate-buffer)
                   ("s" . 2C-split)))
    (unless (lookup-key 2C-mode-map (kbd (car entry)))
      (define-key 2C-mode-map (kbd (car entry)) (cdr entry))))
  (unless (fboundp '2C-command)
    (fset '2C-command 2C-mode-map))
  (when (and (boundp 'ctl-x-map) (keymapp ctl-x-map)
             (null (lookup-key ctl-x-map "6")))
    (define-key ctl-x-map "6" '2C-command))
  (when (and (boundp 'global-map) (keymapp global-map)
             (null (lookup-key global-map (kbd "<f2>"))))
    (define-key global-map (kbd "<f2>") '2C-command)))

;; `expand.el' declares these abbrev-expansion jump keys in `abbrev-map'.
;; The headless preloaded C-x prefix already has the abbrev submap, so seed
;; only the two standard holes when that submap exists.
(when (and (boundp 'ctl-x-map) (keymapp ctl-x-map))
  (let ((prefix (lookup-key ctl-x-map "a")))
    (when (keymapp prefix)
      (unless (lookup-key prefix "n")
        (define-key prefix "n" 'expand-jump-to-next-slot))
      (unless (lookup-key prefix "p")
        (define-key prefix "p" 'expand-jump-to-previous-slot)))))

;; GNU's batch startup leaves Mouse Wheel mode's default value on but does
;; not install GUI scroll bindings.  The runtime may have installed them
;; during GUI frontend setup; remove those exact bindings after initialization.
(defun emacs-parity-misc--remove-headless-gui-bindings ()
  "Remove GUI-only global bindings from a noninteractive map."
  (when (and (boundp 'noninteractive) noninteractive
             (boundp 'global-map) (keymapp global-map)
             (fboundp 'define-key))
    (when (and (boundp 'mouse-wheel--installed-bindings-alist)
               mouse-wheel--installed-bindings-alist)
      (dolist (binding mouse-wheel--installed-bindings-alist)
        (when (eq (lookup-key global-map (car binding)) (cdr binding))
          (define-key global-map (car binding) nil t)))
      (setq mouse-wheel--installed-bindings-alist nil))
    (dolist (key '([left-fringe] [right-fringe] [left-margin] [right-margin]
                   [touchscreen-drag] [touchscreen-hold] [touchscreen-pinch]
                   [touchscreen-restart-drag] [touchscreen-scroll]
                   [horizontal-scroll-bar mouse-1]
                   [vertical-scroll-bar mouse-1]))
      (when (lookup-key global-map key)
        (define-key global-map key nil t)))
    ;; The GUI startup map installs wheel events in global and window chrome.
    ;; Batch GNU has none of these map entries, including modified wheel keys.
    (dolist (zone '(left-fringe left-margin right-fringe right-margin))
      (when (lookup-key global-map (vector zone))
        (define-key global-map (vector zone) nil t)))
    (dolist (zone '(header-line horizontal-scroll-bar mode-line vertical-scroll-bar))
      (dolist (event '("<mouse-4>" "<mouse-5>" "<mouse-6>" "<mouse-7>"
                          "<wheel-down>" "<wheel-left>" "<wheel-right>" "<wheel-up>"))
        (let ((key (vconcat (vector zone) (kbd event))))
          (when (lookup-key global-map key)
            (define-key global-map key nil t)))))
    (dolist (modifier '("" "C-" "C-M-" "M-" "S-"))
      (dolist (event '("<mouse-4>" "<mouse-5>" "<mouse-6>" "<mouse-7>"
                          "<wheel-down>" "<wheel-left>" "<wheel-right>" "<wheel-up>"))
        (let ((key (kbd (concat modifier event))))
          (when (lookup-key global-map key)
            (define-key global-map key nil t)))))
    (when (null (lookup-key global-map (kbd "C-c ^")))
      (define-key global-map (kbd "C-c ^") (make-sparse-keymap)))))

(emacs-parity-misc--remove-headless-gui-bindings)
(unless (bound-and-true-p after-init-time)
  (when (fboundp 'add-hook)
    (add-hook 'after-init-hook
              #'emacs-parity-misc--remove-headless-gui-bindings)))


(unless (boundp 'vc-ignore-dir-regexp)
  (defvar vc-ignore-dir-regexp
    (if (boundp 'locate-dominating-stop-dir-regexp)
        locate-dominating-stop-dir-regexp
      "\\`\\(?:[\\/][\\/][^\\/]+\\|/\\(?:net\\|afs\\|\\.\\.\\.\\)/\\)\\'")
    "Regexp matching directory names that are not under VC's control."))

;; vc-hooks.el
(unless (fboundp 'vc-find-root)
  (defun vc-find-root (file witness)
    "Find the root of a checked out project.
The function walks up the directory tree from FILE looking for WITNESS.
If WITNESS is not found, return nil, otherwise return the root."
    (let ((locate-dominating-stop-dir-regexp
           (or vc-ignore-dir-regexp
               (and (boundp 'locate-dominating-stop-dir-regexp)
                    locate-dominating-stop-dir-regexp))))
      (locate-dominating-file file witness))))

;; The backend entry points can load their GNU providers on demand.
(unless (fboundp 'vc-git-root)
  (autoload 'vc-git-root "vc-git"))
(unless (fboundp 'vc-hg-root)
  (autoload 'vc-hg-root "vc-hg"))

;;;; --- coding systems (international/mule*.el) ------------------------

;; international/mule-cmds.el
(unless (boundp 'sort-coding-systems-predicate)
  (defvar sort-coding-systems-predicate nil
    "If non-nil, a predicate function to sort coding systems.
It is called with two coding systems, and should return t if the first
one is \"less\" than the second."))

(unless (fboundp 'sort-coding-systems)
  (defun sort-coding-systems (codings)
    "Sort coding system list CODINGS by a priority of each coding system.
Return the sorted list.  CODINGS is modified by side effects.
If the variable `sort-coding-systems-predicate' is non-nil, it is used to
sort CODINGS instead."
    (cond
     (sort-coding-systems-predicate
      (sort codings sort-coding-systems-predicate))
     ;; Priority subsystem unavailable: degenerate (stable, no-reorder) sort.
     ((not (and (fboundp 'coding-system-priority-list)
                (fboundp 'coding-system-base)
                (fboundp 'coding-system-get)
                (fboundp 'coding-system-type)
                (fboundp 'coding-system-category)))
      codings)
     (t
      (let* ((from-priority (coding-system-priority-list))
             (most-preferred (car from-priority))
             (lang-preferred
              (and (fboundp 'get-language-info)
                   (boundp 'current-language-environment)
                   (get-language-info current-language-environment
                                      'coding-system)))
             (func (lambda (x)
                     (let ((base (coding-system-base x)))
                       ;; Priority number 0..255 as PMMLCEII bits:
                       ;; P: most preferred.  MM: mime-charset rank.
                       ;; L: current lang env.  C: in category list.
                       ;; E: not XXX-with-esc.  II: iso-2022 rank.
                       (logior
                        (ash (if (eq base most-preferred) 1 0) 7)
                        (ash
                         (let ((mime (coding-system-get base :mime-charset)))
                           (if mime
                               (cond ((string-match-p "utf-16"
                                                      (symbol-name mime))
                                      2)
                                     ((string-match-p "^x-"
                                                      (symbol-name mime))
                                      1)
                                     (t 3))
                             0))
                         5)
                        (ash (if (memq base lang-preferred) 1 0) 4)
                        (ash (if (memq base from-priority) 1 0) 3)
                        (ash (if (string-match-p "-with-esc\\'"
                                                 (symbol-name base))
                                 0 1)
                             2)
                        (if (eq (coding-system-type base) 'iso-2022)
                            (let ((category (coding-system-category base)))
                              (cond
                               ((or (eq category 'coding-category-iso-8-1)
                                    (eq category 'coding-category-iso-8-2))
                                2)
                               ((or (eq category 'coding-category-iso-7-tight)
                                    (eq category 'coding-category-iso-7))
                                1)
                               (t 0)))
                          1))))))
        (sort codings (lambda (x y)
                        (> (funcall func x) (funcall func y)))))))))

;; international/mule.el
(unless (fboundp 'set-selection-coding-system)
  (defun set-selection-coding-system (coding-system)
    "Make CODING-SYSTEM used for communicating with other X clients."
    (interactive "zCoding system for X selection: ")
    (when (fboundp 'check-coding-system)
      (check-coding-system coding-system))
    (setq selection-coding-system coding-system)))

;;;; --- pcomplete (pcomplete.el) --------------------------------------

(let ((current (and (fboundp 'pcomplete-uniquify-list)
                    (symbol-function 'pcomplete-uniquify-list)))
      (target (and (fboundp 'pcomplete-uniqify-list)
                   (symbol-function 'pcomplete-uniqify-list))))
  ;; Org's compatibility layer can install the new spelling as an alias to
  ;; the obsolete spelling before either function exists.  `fboundp' regards
  ;; that unresolved alias as bound, so the old unconditional reverse alias
  ;; below would create an indirect-function cycle.  Drop only that broken
  ;; alias and keep any real implementation supplied by the host.
  (when (and (eq current 'pcomplete-uniqify-list)
             (not (functionp target)))
    (fmakunbound 'pcomplete-uniquify-list)))

(unless (fboundp 'pcomplete-uniquify-list)
  (defun pcomplete-uniquify-list (sequence)
    "Sort and remove multiples in SEQUENCE.
SEQUENCE should be a vector or list of strings."
    (sort (delete-dups (append sequence nil)) #'string-lessp)))

(unless (fboundp 'pcomplete-uniqify-list)     ; obsolete alias, since 27.1
  (defalias 'pcomplete-uniqify-list #'pcomplete-uniquify-list))

;;;; --- tree-sitter font-lock rules (treesit.el) ----------------------

(unless (fboundp 'treesit-available-p)
  (defun treesit-available-p ()
    "Return t only when the external tree-sitter library is usable."
    (require 'emacs-cc-treesit-1)
    (emacs-cc-treesit-available-p)))


;;;; --- cl-generic generalizers (emacs-lisp/cl-generic.el) ------------

;; Fallback constructor if the cl--generic-generalizer struct is not loaded.
(unless (fboundp 'cl-generic-make-generalizer)
  (defun cl-generic-make-generalizer (name priority tagcode-function
                                           specializers-function)
    "Build a generalizer record (minimal, matches the cl-defstruct layout)."
    (record 'cl--generic-generalizer name priority
            tagcode-function specializers-function)))

(unless (fboundp 'cl-generic-define-generalizer)
  (defmacro cl-generic-define-generalizer (name priority tagcode-function
                                                specializers-function)
    "Define a new kind of generalizer.
NAME is the name of the variable that will hold it.  PRIORITY defines which
generalizer takes precedence.  TAGCODE-FUNCTION returns code computing the tag
of a value; SPECIALIZERS-FUNCTION maps a tag to matching specializers."
    (declare (indent 1) (debug (symbolp body)))
    `(defconst ,name
       (cl-generic-make-generalizer
        ',name ,priority ,tagcode-function ,specializers-function))))

;;;; --- widgets (wid-edit.el) -----------------------------------------

(unless (fboundp 'define-widget)
  (defun define-widget (name class doc &rest args)
    "Define a new widget type named NAME from CLASS.
CLASS should be an existing widget type, or nil to create from scratch.
DOC is a documentation string for the widget."
    (declare (doc-string 3) (indent defun))
    (unless (or (null doc) (stringp doc))
      (error "Widget documentation must be nil or a string"))
    (put name 'widget-type (cons class args))
    (put name 'widget-documentation (purecopy doc))
    name))

;;;; --- cl-eval-when (emacs-lisp/cl-macs.el) --------------------------

;; This runtime always interprets (never byte-/native-compiles user init), so
;; `macroexp-compiling-p' is effectively nil and the stock macro reduces to its
;; interpreted branch: run BODY only when `eval'/`:execute' is requested.
(unless (fboundp 'cl-eval-when)
  (defmacro cl-eval-when (when &rest body)
    "Control when BODY is evaluated.
If `eval' (or `:execute') is in WHEN, BODY is evaluated when interpreted.

\(fn (WHEN...) BODY...)"
    (declare (indent 1) (debug (sexp body)))
    (and (or (memq 'eval when) (memq :execute when))
         (cons 'progn body))))

;;;; --- processes (get-process) ---------------------------------------

;; C primitive; reconstruct via `process-list'.  Returns nil when there is no
;; such process, which is correct real semantics for an empty process table.
(unless (fboundp 'get-process)
  (defun get-process (name)
    "Return the process named NAME (a string), or nil if there is none.
NAME may also be a process; if so, the value is that process."
    (cond
     ((and (fboundp 'processp) (processp name)) name)
     ((not (stringp name)) nil)
     ((fboundp 'process-list)
      (catch 'found
        (dolist (p (process-list))
          (when (and (fboundp 'process-name) (equal (process-name p) name))
            (throw 'found p)))
        nil))
     (t nil))))

;;;; --- f.el file helpers (MELPA `f') ---------------------------------

(unless (fboundp 'f-read-text)
  (defun f-read-text (path &optional coding)
    "Read the text contents of file at PATH using CODING (default `utf-8')."
    (with-temp-buffer
      (let ((coding-system-for-read (or coding 'utf-8)))
        (insert-file-contents path))
      (buffer-string))))

(unless (fboundp 'f-write-text)
  (defun f-write-text (text coding path)
    "Write TEXT to PATH using CODING, replacing any existing contents."
    (with-temp-buffer
      (insert text)
      (let ((coding-system-for-write coding))
        (write-region (point-min) (point-max) path nil 'silent)))))

(unless (fboundp 'f-append-text)
  (defun f-append-text (text coding path)
    "Append TEXT to PATH using CODING."
    (with-temp-buffer
      (insert text)
      (let ((coding-system-for-write coding))
        (write-region (point-min) (point-max) path :append 'silent)))))

(unless (fboundp 'f-dirname)
  (defun f-dirname (path)
    "Return the parent directory to PATH (nil if PATH is the root)."
    (let ((parent (file-name-directory
                   (directory-file-name (expand-file-name path)))))
      (unless (and (fboundp 'f-same-p) (f-same-p path parent))
        (if (file-name-absolute-p path)
            (directory-file-name parent)
          (file-relative-name parent))))))

(unless (fboundp 'f-parent) (defalias 'f-parent #'f-dirname))

;;;; --- faces (faces.el) ----------------------------------------------

(unless (fboundp 'face-differs-from-default-p)
  (defun face-differs-from-default-p (face &optional frame)
    "Return non-nil if FACE displays differently from the default face.
If FRAME is given, report on face FACE in that frame.  If FRAME is t, report
on the defaults for face FACE.  If FRAME is nil, use the selected frame."
    (let ((attrs
           (delq :inherit
                 (delq :extend (mapcar 'car face-attribute-name-alist))))
          (differs nil))
      (while (and attrs (not differs))
        (let* ((attr (pop attrs))
               (attr-val (face-attribute face attr frame t)))
          (when (and
                 (not (eq attr-val 'unspecified))
                 (display-supports-face-attributes-p (list attr attr-val)
                                                     frame))
            (setq differs attr))))
      differs)))

;;;; --- connection-local profiles (files-x.el) ------------------------

(unless (boundp 'connection-local-profile-alist)
  (defvar connection-local-profile-alist nil
    "Alist mapping connection profiles to variable lists."))

(unless (boundp 'connection-local-criteria-alist)
  (defvar connection-local-criteria-alist nil
    "Alist mapping connection criteria to a list of profile names."))

(unless (fboundp 'connection-local-normalize-criteria)
  (defsubst connection-local-normalize-criteria (criteria)
    "Normalize plist CRITERIA according to properties.
Return a reordered plist."
    (mapcan (lambda (property)
              (let ((value (plist-get criteria property)))
                (and value (list property value))))
            '(:application :protocol :user :machine))))

(unless (fboundp 'connection-local-set-profile-variables)
  (defun connection-local-set-profile-variables (profile variables)
    "Map the symbol PROFILE to a list of variable settings VARIABLES."
    (setf (alist-get profile connection-local-profile-alist) variables)))

(unless (fboundp 'connection-local-set-profiles)
  (defun connection-local-set-profiles (criteria &rest profiles)
    "Add PROFILES for CRITERIA (a plist identifying a connection)."
    (unless (listp criteria)
      (error "Wrong criteria `%s'" criteria))
    (dolist (profile profiles)
      (unless (assq profile connection-local-profile-alist)
        (error "No such connection profile `%s'" (symbol-name profile))))
    (let* ((criteria (connection-local-normalize-criteria criteria))
           (slot (assoc criteria connection-local-criteria-alist)))
      (if slot
          (setcdr slot (delete-dups (append (cdr slot) profiles)))
        (setq connection-local-criteria-alist
              (cons (cons criteria (delete-dups profiles))
                    connection-local-criteria-alist))))))

;;;; --- data.c: add-variable-watcher / remove-variable-watcher /
;;;;             get-variable-watchers (T62 + T63) -------------------

;; The reusable foundation owns registry and dispatch policy. The standalone
;; evaluator calls the dispatcher before semantic dynamic/global writes and
;; checks one activation flag when no watcher exists. Buffer-local policy
;; supplies WHERE and inhibits internal context swaps.

;; Unwatched dynamic writes probe this registry too. Leave headroom for the
;; built-in watchers so changes in symbol intern order do not deepen those probes.
(defvar emacs-parity-misc--variable-watchers (make-hash-table :test 'eq :size 128)
  "SYMBOL -> watch functions, most recently added first.")
(defvar emacs-parity-misc--has-user-watchers nil
  "Non-nil when user callbacks require private local-cell name resolution.")
(defvar nelisp--defvaralias-notifications (make-hash-table :test 'eq)
  "Alias/base names mapped to their canonical copied-cell variable.")
(defvar emacs-parity-misc--has-copied-aliases
  (> (hash-table-count nelisp--defvaralias-notifications) 0)
  "Non-nil when copied variable aliases need write notifications.")
(defvar emacs-parity-misc--watching nil
  "Variables whose callbacks are currently running.")
(defvar emacs-parity-misc--inhibit-watchers nil
  "Internal mirror/swap writes are not semantic assignments.")

(defun emacs-parity-misc--remove-equal (item list)
  "Return LIST with all elements equal to ITEM removed."
  (let (out)
    (dolist (x list) (unless (equal x item) (push x out)))
    (nreverse out)))

(defun emacs-parity-misc--nil-unwatched-p (symbol)
  "Non-nil when no consumer of SYMBOL acts on `set' with a nil value.
Every watcher must be a symbol with the property `nelisp--ignores-nil',
and SYMBOL must have no copied alias to mirror."
  (let ((watchers (gethash symbol emacs-parity-misc--variable-watchers))
        (quiet t))
    (and watchers
         (not (and (boundp 'nelisp--defvaralias-notifications)
                   (symbolp (gethash symbol nelisp--defvaralias-notifications 0))))
         (progn
           (while (and quiet watchers)
             (setq quiet (and (symbolp (car watchers))
                              (get (car watchers) 'nelisp--ignores-nil))
                   watchers (cdr watchers)))
           quiet))))

(defun emacs-parity-misc--watcher-flag-1 (symbol)
  "Bring the trapped-write state of SYMBOL alone up to date.
The registries of every other symbol are unchanged, so adding many
watchers does not rescan all of them each time."
  (let* ((home 'emacs-parity-misc--variable-watchers)
         (had (get home 'nelisp--trapped))
         (had-quiet (get home 'nelisp--quiet))
         (was (memq symbol had))
         (was-quiet (memq symbol had-quiet))
         (want (or (gethash symbol emacs-parity-misc--variable-watchers)
                   (and (boundp 'nelisp--defvaralias-notifications)
                        (symbolp (gethash symbol nelisp--defvaralias-notifications 0)))))
         (quiet (and want (emacs-parity-misc--nil-unwatched-p symbol))))
    (unless (and (eq (null was) (null want)) (eq (null was-quiet) (null quiet)))
      (nelisp--env-globals-op 'variable-set-trapped symbol
                              (and want (if quiet 2 t))))
    (cond ((and want (not was)) (put home 'nelisp--trapped (cons symbol had)))
          ((and was (not want)) (put home 'nelisp--trapped (delq symbol had))))
    (cond ((and quiet (not was-quiet)) (put home 'nelisp--quiet (cons symbol had-quiet)))
          ((and was-quiet (not quiet)) (put home 'nelisp--quiet (delq symbol had-quiet))))))

(defun emacs-parity-misc--watcher-flag (&optional symbol)
  "Enable write notifications for user watchers or copied variable aliases.
Also mark exactly the watched and alias-notified symbols as trapped:
GNU `add-variable-watcher' sets the symbol's trapped_write, and only
writes to such a symbol leave the in-line store (data.c set_internal,
bytecode.c Bvarset).  The evaluator's in-line setters and binders read
that per-symbol field, so it must equal the registries.
With SYMBOL, only that symbol's watchers changed."
  (setq emacs-parity-misc--has-user-watchers
        (> (hash-table-count emacs-parity-misc--variable-watchers) 0)
        emacs-parity-misc--has-copied-aliases
        (> (hash-table-count nelisp--defvaralias-notifications) 0))
  (when (and symbol (fboundp 'nelisp--env-globals-op))
    (emacs-parity-misc--watcher-flag-1 symbol))
  (when (and (null symbol) (fboundp 'nelisp--env-globals-op))
    ;; The trapped set lives on a property: this runs from `defvaralias'
    ;; during bootstrap, before any new global of this file is defined.
    (let ((want nil) (quiet nil)
          (had (get 'emacs-parity-misc--variable-watchers 'nelisp--trapped))
          (had-quiet (get 'emacs-parity-misc--variable-watchers 'nelisp--quiet)))
      (maphash (lambda (k _v)
                 (push k want)
                 (when (emacs-parity-misc--nil-unwatched-p k) (push k quiet)))
               emacs-parity-misc--variable-watchers)
      (when (boundp 'nelisp--defvaralias-notifications)
        (maphash (lambda (k v) (when (symbolp v) (push k want)))
                 nelisp--defvaralias-notifications))
      (dolist (sym had)
        (unless (memq sym want)
          (nelisp--env-globals-op 'variable-set-trapped sym nil)))
      (dolist (sym want)
        (unless (memq sym had)
          (nelisp--env-globals-op 'variable-set-trapped sym
                                  (if (memq sym quiet) 2 t))))
      ;; Whether its watchers ignore nil can change while a symbol stays trapped.
      (dolist (sym quiet)
        (when (and (memq sym had) (not (memq sym had-quiet)))
          (nelisp--env-globals-op 'variable-set-trapped sym 2)))
      (dolist (sym had-quiet)
        (when (and (memq sym want) (not (memq sym quiet)))
          (nelisp--env-globals-op 'variable-set-trapped sym t)))
      (put 'emacs-parity-misc--variable-watchers 'nelisp--trapped want)
      (put 'emacs-parity-misc--variable-watchers 'nelisp--quiet quiet)))
  (when (fboundp 'nelisp--env-globals-op)
    (nelisp--env-globals-op 'variable-watchers nil
                           (or emacs-parity-misc--has-user-watchers
                               (and (boundp 'nelisp--defvaralias-registry)
                                    nelisp--defvaralias-registry t)))))

(defun emacs-parity-misc--watcher-symbol (symbol)
  (unless (symbolp symbol)
    (signal 'wrong-type-argument (list 'symbolp symbol)))
  (if (fboundp 'indirect-variable) (indirect-variable symbol) symbol))

(defun emacs-parity-misc--notify
    (emacs-watch--symbol emacs-watch--value emacs-watch--operation emacs-watch--where)
  "Notify consumers before mirroring a pending dynamic variable write.
Callbacks see the old values, and a signal/throw cancels the write.
Private lexical names avoid collisions with a consumer's dynamic bindings."
  ;; Most writes are unrelated to either registry. Do not resolve variable
  ;; aliases or scan the registry for those writes: this callback is also on
  ;; the evaluator's hot dynamic-binding path during real package loading.
  ;; Alias bookkeeping alone must not make unrelated writes inspect symbol
  ;; properties. Public registry matches retain their existing fast path;
  ;; only a user-watched private local cell needs its logical name resolved.
  (when (and (not emacs-parity-misc--inhibit-watchers)
             ;; Canonical names are symbols, including nil.  A numeric missing
             ;; value distinguishes an alias to nil from an unrelated write.
             (or (and emacs-parity-misc--has-copied-aliases
                      (symbolp (gethash emacs-watch--symbol nelisp--defvaralias-notifications 0)))
                 (gethash emacs-watch--symbol emacs-parity-misc--variable-watchers)
                 (and emacs-parity-misc--has-user-watchers
                      (let ((emacs-watch--local-variable
                             (get emacs-watch--symbol 'nelisp--buffer-local-variable)))
                        (and emacs-watch--local-variable
                             (gethash emacs-watch--local-variable
                                      emacs-parity-misc--variable-watchers))))))
    ;; Keep the physical written cell for copied-alias mirroring. Watchers
    ;; receive the public variable and the local cell's owning buffer instead.
    (let ((emacs-watch--written-symbol emacs-watch--symbol)
          (emacs-watch--local-variable
           (and emacs-parity-misc--has-user-watchers
                (not (gethash emacs-watch--symbol emacs-parity-misc--variable-watchers))
                (not (symbolp (gethash emacs-watch--symbol
                                       nelisp--defvaralias-notifications 0)))
                (get emacs-watch--symbol 'nelisp--buffer-local-variable))))
      (when emacs-watch--local-variable
        (unless emacs-watch--where
          (setq emacs-watch--where
                (get emacs-watch--symbol 'nelisp--buffer-local-buffer)))
        (setq emacs-watch--symbol emacs-watch--local-variable))
      (setq emacs-watch--symbol
            (if (eq emacs-watch--operation 'defvaralias) emacs-watch--symbol
              (emacs-parity-misc--watcher-symbol emacs-watch--symbol)))
      (let ((emacs-watch--watchers
             (gethash emacs-watch--symbol emacs-parity-misc--variable-watchers)))
        (when (and emacs-watch--watchers
                   (not (memq emacs-watch--symbol emacs-parity-misc--watching)))
          (unless (or (and emacs-watch--where (not (eq emacs-watch--where 'default)))
                      (memq emacs-watch--operation '(defvaralias makunbound set-default)))
            ;; data.c set_internal: `set' of an automatically local
            ;; variable creates the binding in this buffer and names it.
            (when (and (fboundp 'local-variable-p)
                       (or (local-variable-p emacs-watch--symbol)
                           ;; A `let' names it too (data.c specbind ->
                           ;; set_internal with SET_INTERNAL_BIND).
                           (and (memq emacs-watch--operation '(set let))
                                (local-variable-if-set-p emacs-watch--symbol))))
              (setq emacs-watch--where (current-buffer))))
          (when (eq emacs-watch--where 'default) (setq emacs-watch--where nil))
          (let ((emacs-parity-misc--watching
                 (cons emacs-watch--symbol emacs-parity-misc--watching)))
            (dolist (emacs-watch--watcher emacs-watch--watchers)
              (funcall emacs-watch--watcher emacs-watch--symbol
                       (condition-case nil emacs-watch--value (void-variable nil))
                       (if (eq emacs-watch--operation 'set-default) 'set emacs-watch--operation)
                       emacs-watch--where)))))
      ;; Alias mirroring follows callbacks so they retain GNU's old-value
      ;; visibility, and a callback that signals still cancels the write.
      (when (and (fboundp 'nelisp--alias-write-mirrors)
                 (not (memq emacs-watch--operation '(defvaralias makunbound)))
                 (symbolp (gethash emacs-watch--written-symbol nelisp--defvaralias-notifications 0)))
        ;; An unlet notification can carry the runtime's void-cell sentinel.
        ;; Reading that argument signals, including for unrelated variables;
        ;; consume it only for aliases, and preserve a void restoration.
        (if (condition-case nil (progn emacs-watch--value t) (void-variable nil))
            (nelisp--alias-write-mirrors emacs-watch--written-symbol
                                       emacs-watch--value emacs-watch--operation)
          (nelisp--alias-write-mirrors emacs-watch--written-symbol nil 'unlet-void)))))
  nil)

(unless (fboundp 'add-variable-watcher)
  (defun add-variable-watcher (symbol watch-function)
    "Register WATCH-FUNCTION for SYMBOL. Existing entries retain their order."
    (setq symbol (emacs-parity-misc--watcher-symbol symbol))
    (when (or (null symbol) (eq symbol t) (keywordp symbol)
              (and (fboundp 'nelisp--env-globals-op)
                   (nelisp--env-globals-op 'is-constant symbol)))
      (signal 'trapping-constant (list symbol)))
    (let ((existing (gethash symbol emacs-parity-misc--variable-watchers)))
      (unless (member watch-function existing)
        (puthash symbol (cons watch-function existing)
                 emacs-parity-misc--variable-watchers)))
    (emacs-parity-misc--watcher-flag symbol)
    nil))

(unless (fboundp 'remove-variable-watcher)
  (defun remove-variable-watcher (symbol watch-function)
    "Remove WATCH-FUNCTION from SYMBOL using equal comparison."
    (setq symbol (emacs-parity-misc--watcher-symbol symbol))
    (let ((left (emacs-parity-misc--remove-equal
                 watch-function (gethash symbol emacs-parity-misc--variable-watchers))))
      (if left (puthash symbol left emacs-parity-misc--variable-watchers)
        (remhash symbol emacs-parity-misc--variable-watchers)))
    (emacs-parity-misc--watcher-flag symbol)
    nil))

(unless (fboundp 'get-variable-watchers)
  (defun get-variable-watchers (symbol)
    "Return SYMBOL's watchers in most recently added first order."
    ;; data.c checks nothing: what is no symbol has no watchers.
    (and (symbolp symbol)
         (gethash (emacs-parity-misc--watcher-symbol symbol)
                  emacs-parity-misc--variable-watchers))))

;; `functionp' (special forms answer nil) is the prelude's GNU 31
;; FUNCTIONP since 71d92883f; the wrapper that used to live here is gone.

;; Batch GNU installs the toolbar menu plus `tab-line.el' global events.
;; The runtime's early image omits them, so preserve these canonical entries.
(when (and (boundp 'global-map) (keymapp global-map))
  (define-key global-map [tool-bar]
    '(menu-item "tool bar" ignore :filter tool-bar-make-keymap))
  (define-key global-map [tab-line down-mouse-3] 'tab-line-context-menu)
  (define-key global-map [tab-line drag-mouse-1] 'tab-line-mouse-move-tab)
  (define-key global-map [tab-line mouse-4] 'tab-line-hscroll-left)
  (define-key global-map [tab-line mouse-5] 'tab-line-hscroll-right)
  (define-key global-map [tab-line wheel-up] 'tab-line-hscroll-left)
  (define-key global-map [tab-line wheel-down] 'tab-line-hscroll-right)
  (define-key global-map [tab-line wheel-left] 'tab-line-hscroll-left)
  (define-key global-map [tab-line wheel-right] 'tab-line-hscroll-right)
  (define-key global-map [tab-line S-mouse-4] 'tab-line-switch-to-prev-tab)
  (define-key global-map [tab-line S-mouse-5] 'tab-line-switch-to-next-tab)
  (define-key global-map [tab-line S-wheel-up] 'tab-line-switch-to-prev-tab)
  (define-key global-map [tab-line S-wheel-down] 'tab-line-switch-to-next-tab)
  (define-key global-map [tab-line S-wheel-left] 'tab-line-switch-to-prev-tab)
  (define-key global-map [tab-line S-wheel-right] 'tab-line-switch-to-next-tab))

(defun emacs-parity-misc--align-calendar-scroll-map ()
  (when (and noninteractive (boundp 'calendar-mode-map)
             (keymapp calendar-mode-map))
    (define-key calendar-mode-map [vertical-scroll-bar mouse-1]
      'calendar-scroll-left)
    (define-key calendar-mode-map [vertical-scroll-bar drag-mouse-1]
      'calendar-scroll-left)
    (define-key calendar-mode-map [vertical-scroll-bar mouse-3]
      'calendar-scroll-right)
    (define-key calendar-mode-map [vertical-scroll-bar drag-mouse-3]
      'calendar-scroll-right)))
(eval-after-load 'calendar
  '(emacs-parity-misc--align-calendar-scroll-map))
(when (featurep 'calendar)
  (emacs-parity-misc--align-calendar-scroll-map))

(provide 'emacs-parity-misc)

;;; emacs-parity-misc.el ends here


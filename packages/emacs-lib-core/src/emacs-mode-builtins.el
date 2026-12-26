;;; emacs-mode-builtins.el --- Major-mode bridges  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Track H (2026-05-03) — Layer 2.
;;
;; Bridges the Emacs unprefixed major-mode framework to the
;; substrate in `emacs-mode.el'.  Function definitions use a
;; host-aware install gate: host Emacs keeps its builtin/simple.el
;; mode framework, while standalone NeLisp overwrites bootstrap stubs
;; with the real mode substrate.  Variables are still gated on
;; `unless (boundp ...)' so host-owned special variables win.
;;
;; Bridged today:
;;   - Variables: major-mode / mode-name / auto-mode-alist /
;;     fundamental-mode-hook / text-mode-hook /
;;     emacs-lisp-mode-hook / change-major-mode-after-body-hook /
;;     after-change-major-mode-hook
;;   - Functions: fundamental-mode / text-mode / emacs-lisp-mode /
;;     run-mode-hooks / kill-all-local-variables / set-auto-mode
;;   - Macro: define-derived-mode
;;
;; Deferred to later γ phases:
;;   - real font-lock-mode integration (= currently no-op)
;;   - syntax-table per-mode binding
;;   - mode-line-format integration

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- major/minor mode state lives on ec-buffers.
;;; Code:

(require 'emacs-mode)

;;;; --- variable bridges ----------------------------------------------

(unless (boundp 'major-mode)
  (defvar major-mode 'fundamental-mode
    "Track H bridge: the active major-mode symbol."))

(unless (boundp 'mode-name)
  (defvar mode-name "Fundamental"
    "Track H bridge: human-readable mode name."))

(unless (boundp 'mode-line-format)
  (defvar mode-line-format " %b "
    "Track H bridge: default mode-line format for preloaded buffers."))

;; `auto-mode-alist' is GNU files.el's (emacs-files-gnu.el).

(unless (boundp 'fundamental-mode-hook)
  (defvar fundamental-mode-hook nil
    "Track H bridge: hook run when entering `fundamental-mode'."))

;; NOTE (Doc 33 §8 item 221): do NOT pre-defvar `text-mode-hook' here.
;; Vendor text-mode.el owns it (as a defcustom whose standalone replay
;; becomes a plain `defvar' with the default
;; \\='(text-mode-hook-identify)); pre-binding it to nil made that
;; vendor `defvar' a no-op, leaving the hook empty on the standalone
;; reader.  `emacs-mode-text-mode' already guards its reference with
;; `boundp', so leaving the variable undefined until vendor text-mode.el
;; loads is safe.

(unless (boundp 'emacs-lisp-mode-hook)
  (defvar emacs-lisp-mode-hook nil
    "Track H bridge: hook run when entering `emacs-lisp-mode'."))

(unless (boundp 'change-major-mode-after-body-hook)
  (defvar change-major-mode-after-body-hook nil
    "Track H bridge: ran by every derived mode's body, after the
parent mode is initialised but before the user hooks fire."))

(unless (boundp 'after-change-major-mode-hook)
  (defvar after-change-major-mode-hook nil
    "Track H bridge: ran after every major-mode switch completes."))

;; T62: `mode-line-major-mode-keymap' (bindings.el) was void anywhere in
;; src/ -- the load matrix hit `(void-variable mode-line-major-mode-keymap)'
;; for `minions'.  Real Emacs's own value also binds a `down-mouse-3'
;; minor-modes menu (a GUI mouse-menu of every minor mode's toggle,
;; filtered through `bindings--sort-menu-keymap') and a `down-mouse-1'
;; major-mode menu (`mouse-menu-major-mode-map'); both are pure menu-bar
;; affordances with no headless/batch equivalent yet in this runtime.
;; Following `button-buffer-map''s own precedent (Doc 51 T52: match the
;; real variable "in kind (a keymap), if not in content"), this keeps
;; only the one binding that has a real, testable, non-menu meaning --
;; `mouse-2' -> `describe-mode' -- rather than fabricate the minor-modes
;; submenu's content.
(unless (boundp 'mode-line-major-mode-keymap)
  (defvar mode-line-major-mode-keymap
    (let ((map (make-sparse-keymap)))
      (define-key map [mode-line mouse-2] 'describe-mode)
      map)
    "Track H bridge: reduced `mode-line-major-mode-keymap' (bindings.el).
See the comment above this defvar for why the minor-modes/major-mode
mouse menus are omitted."))

;; T62 (re-run discovery): re-running `minions' past the
;; `mode-line-major-mode-keymap' fix above hit a sibling gap,
;; `(void-variable mode-line-minor-mode-keymap)' -- same bindings.el
;; family, same reduction rationale (real Emacs binds a `down-mouse-3'
;; minor-modes menu on both the `mode-line' and `header-line' event
;; types; this keeps only the two non-menu bindings: `mouse-2' ->
;; `mode-line-minor-mode-help', `down-mouse-1' -> `mouse-minor-mode-menu').
(unless (boundp 'mode-line-minor-mode-keymap)
  (defvar mode-line-minor-mode-keymap
    (let ((map (make-sparse-keymap)))
      (define-key map [mode-line mouse-2] 'mode-line-minor-mode-help)
      (define-key map [mode-line down-mouse-1] 'mouse-minor-mode-menu)
      map)
    "Track H bridge: reduced `mode-line-minor-mode-keymap' (bindings.el).
See the comment above this defvar for why the minor-modes mouse menu
is omitted."))

;;;; --- function bridges ----------------------------------------------

(defun emacs-mode-builtins--function-cell-live-p (symbol)
  "Return non-nil when SYMBOL has a usable function cell."
  (and (fboundp symbol)
       (condition-case nil
           (symbol-function symbol)
         (error nil))))

(defun emacs-mode-builtins--install-function-p (symbol)
  "Return non-nil when SYMBOL should be installed as an unprefixed bridge."
  (or (not (boundp 'emacs-version))
      (get symbol 'emacs-stub-bulk)
      (not (stringp emacs-version))
      (not (emacs-mode-builtins--function-cell-live-p symbol))))

(defun emacs-mode-builtins--make-mode-line-mouse-map (mouse function)
  "Return a sparse mode-line keymap binding MOUSE to FUNCTION."
  (let ((map (make-sparse-keymap)))
    (define-key map (vector 'mode-line mouse) function)
    map))

(defun emacs-mode-builtins--substitute-command-keys-reduced
    (string &optional _no-face)
  "Return a reduced `substitute-command-keys' expansion for STRING.

This standalone-oriented fallback handles only three Emacs escape forms:
`\\<MAPVAR>' by removing the sequence, `\\[COMMAND]' by substituting
`M-x COMMAND', and `\\=' by unescaping the following character.  It does
not attempt real keymap lookup or face interpolation."
  (let ((index 0)
        (length (length string))
        (parts nil))
    (while (< index length)
      (cond
       ((and (<= (+ index 4) length)
             (string= (substring string index (+ index 4)) "\\=\\="))
        (push "=" parts)
        (setq index (+ index 4)))
       ((and (<= (+ index 4) length)
             (string= (substring string index (+ index 4)) "\\=\\<"))
        (let ((end (string-match ">" string (+ index 4))))
          (setq index (if end (1+ end) length))))
       ((and (<= (+ index 4) length)
             (string= (substring string index (+ index 4)) "\\=\\["))
        (let ((end (string-match "]" string (+ index 4))))
          (if end
              (progn
                (push "M-x " parts)
                (push (substring string (+ index 4) end) parts)
                (setq index (1+ end)))
            (push "\\[" parts)
            (setq index (+ index 4)))))
       ((and (<= (+ index 2) length)
             (string= (substring string index (+ index 2)) "\\<"))
        (let ((end (string-match ">" string (+ index 2))))
          (setq index (if end (1+ end) length))))
       ((and (<= (+ index 2) length)
             (string= (substring string index (+ index 2)) "\\["))
        (let ((end (string-match "]" string (+ index 2))))
          (if end
              (progn
                (push "M-x " parts)
                (push (substring string (+ index 2) end) parts)
                (setq index (1+ end)))
            (push "\\[" parts)
            (setq index (+ index 2)))))
       ((and (<= (+ index 2) length)
             (string= (substring string index (+ index 2)) "\\="))
        (if (< (+ index 2) length)
            (progn
              (push (char-to-string (aref string (+ index 2))) parts)
              (setq index (+ index 3)))
          (push "\\=" parts)
          (setq index (+ index 2))))
       (t
        (push (char-to-string (aref string index)) parts)
        (setq index (1+ index)))))
    (apply #'concat (nreverse parts))))

(defun emacs-mode-builtins--toggle-flag (symbol arg)
  "Update SYMBOL from ARG using minor-mode toggle conventions."
  (set symbol
       (if (null arg)
           (not (and (boundp symbol) (symbol-value symbol)))
         (not (or (eq arg 0)
                  (eq arg -1)
                  (and (numberp arg) (<= arg 0))))))
  nil)

(defmacro emacs-mode-builtins--define-noop-mode (name doc)
  "Define NAME as a headless no-op minor mode with DOC."
  `(progn
     (unless (boundp ',name)
       (defvar ,name nil ,doc))
     (when (emacs-mode-builtins--install-function-p ',name)
       (defalias ',name #'ignore))))

(when (emacs-mode-builtins--install-function-p 'fundamental-mode)
  (defalias 'fundamental-mode #'emacs-mode-fundamental-mode))

(when (emacs-mode-builtins--install-function-p 'text-mode)
  (defalias 'text-mode #'emacs-mode-text-mode))

(when (emacs-mode-builtins--install-function-p 'emacs-lisp-mode)
  (defalias 'emacs-lisp-mode #'emacs-mode-emacs-lisp-mode))

(when (emacs-mode-builtins--install-function-p 'lisp-interaction-mode)
  (defalias 'lisp-interaction-mode #'emacs-mode-lisp-interaction-mode))

(when (emacs-mode-builtins--install-function-p 'run-mode-hooks)
  (defalias 'run-mode-hooks #'emacs-mode-run-mode-hooks))

(defun emacs-mode-builtins--buffer-locals-bridge-p ()
  "Return non-nil when local bindings use the buffer swap bridge."
  (and (fboundp 'emacs-buffer-kill-local-variable)
       (eq (symbol-function 'kill-local-variable)
           (symbol-function 'emacs-buffer-kill-local-variable))))

(defun emacs-mode-builtins--reset-local-variable (symbol)
  "Remove SYMBOL's local binding and restore its default value."
  (if (emacs-mode-builtins--buffer-locals-bridge-p)
      ;; The bridge removes the stored cell but does not restore the live
      ;; value.  Read its default store directly: its default-boundp
      ;; fallback mistakes a formerly void variable's local value for a
      ;; default.  Updating the swap snapshot prevents resurrection on
      ;; the next buffer switch.
      (let ((cell (gethash symbol emacs-buffer--default-values)))
        (kill-local-variable symbol)
        (if (and cell (car cell))
            (progn
              (set symbol (cdr cell))
              (puthash symbol (cdr cell) emacs-buffer--swapped-in))
          (makunbound symbol)
          (remhash symbol emacs-buffer--swapped-in)))
    (kill-local-variable symbol)))

(defun emacs-mode-builtins--set-local-value (symbol value)
  "Set SYMBOL's current local binding to VALUE, including its stored cell."
  (make-local-variable symbol)
  (set symbol value)
  (when (emacs-mode-builtins--buffer-locals-bridge-p)
    (emacs-buffer-set-buffer-local-value symbol (current-buffer) value)
    (puthash symbol value emacs-buffer--swapped-in)))

(defun emacs-mode-builtins--permanent-hook-value (value)
  "Keep permanent hook functions and the global-hook marker in VALUE."
  (let ((kept nil))
    (if (consp value)
        (while (consp value)
          (let ((function (car value)))
            (when (or (eq function t)
                      (and (symbolp function)
                           (get function 'permanent-local-hook)))
              (push function kept)))
          (setq value (cdr value)))
      (unless (or (null value) (stringp value) (vectorp value)
                  (bool-vector-p value))
        (signal 'wrong-type-argument (list 'arrayp value)))
      (setq kept value))
    ;; GNU also calls nreverse for non-list values, including its arrayp
    ;; error for an invalid atomic hook value.
    (nreverse kept)))

(when (emacs-mode-builtins--install-function-p 'kill-all-local-variables)
  (defun kill-all-local-variables (&optional kill-permanent &rest extra)
    "Switch to Fundamental mode and remove current buffer local bindings.
Run `change-major-mode-hook' first.  Preserve `permanent-local' bindings
unless KILL-PERMANENT is non-nil; partially permanent hooks retain only
functions marked with `permanent-local-hook' and the global-hook marker.
Reset the local keymap, syntax and case tables, and mode-line display.

(fn &optional KILL-PERMANENT)"
    (when extra
      (signal 'wrong-number-of-arguments
              (list 'kill-all-local-variables (1+ (length extra)))))
    (run-hooks 'change-major-mode-hook)
    (emacs-mode-builtins--set-local-value 'major-mode 'fundamental-mode)
    (emacs-mode-builtins--set-local-value 'mode-name "Fundamental")
    (setq emacs-mode--current-major-mode 'fundamental-mode
          emacs-mode--current-mode-name "Fundamental")
    (use-local-map nil)
    (dolist (binding (buffer-local-variables))
      (let* ((symbol (if (consp binding) (car binding) binding))
             (permanent (get symbol 'permanent-local)))
        (cond
         ;; These GNU buffer slots are always local and are not reset by
         ;; a major-mode change, even with KILL-PERMANENT.  Mode state and
         ;; invisibility are also always local but are reset explicitly.
         ((memq symbol '(major-mode mode-name buffer-invisibility-spec
                         buffer-file-name default-directory buffer-backed-up
                         buffer-saved-size buffer-auto-save-file-name
                         buffer-read-only buffer-undo-list local-minor-modes
                         mark-active point-before-scroll buffer-file-truename
                         buffer-file-format buffer-auto-save-file-format
                         buffer-display-count buffer-display-time
                         enable-multibyte-characters)))
         ((and (not kill-permanent)
               (memq symbol '(truncate-lines buffer-file-coding-system))))
         ;; GNU's resettable builtin buffer slots use native permanence
         ;; flags rather than the symbol's permanent-local property.
         ((memq symbol '(mode-line-format abbrev-mode overwrite-mode
                         auto-fill-function selective-display
                         selective-display-ellipses tab-width truncate-lines
                         word-wrap ctl-arrow fill-column left-margin
                         local-abbrev-table buffer-display-table
                         cache-long-scans bidi-display-reordering
                         bidi-paragraph-direction bidi-paragraph-separate-re
                         bidi-paragraph-start-re buffer-file-coding-system
                         left-margin-width right-margin-width
                         left-fringe-width right-fringe-width
                         fringes-outside-margins scroll-bar-width
                         scroll-bar-height vertical-scroll-bar
                         horizontal-scroll-bar indicate-empty-lines
                         indicate-buffer-boundaries fringe-indicator-alist
                         fringe-cursor-alist scroll-up-aggressively
                         scroll-down-aggressively header-line-format
                         tab-line-format cursor-type line-spacing
                         text-conversion-style cursor-in-non-selected-windows))
          (emacs-mode-builtins--reset-local-variable symbol))
         ((and (not kill-permanent) permanent)
          (when (and (eq permanent 'permanent-local-hook) (boundp symbol))
            (emacs-mode-builtins--set-local-value
             symbol (emacs-mode-builtins--permanent-hook-value
                     (symbol-value symbol)))))
         (t (emacs-mode-builtins--reset-local-variable symbol)))))
    (when (boundp 'buffer-invisibility-spec)
      (emacs-mode-builtins--set-local-value 'buffer-invisibility-spec t))
    (set-syntax-table (standard-syntax-table))
    (when (and (fboundp 'standard-case-table) (fboundp 'set-case-table))
      (set-case-table (standard-case-table)))
    (when (and (fboundp 'standard-category-table) (fboundp 'set-category-table))
      (set-category-table (standard-category-table)))
    (when (boundp 'local-abbrev-table)
      (setq local-abbrev-table (default-value 'local-abbrev-table)))
    (force-mode-line-update)
    nil))

;; `set-auto-mode' is GNU files.el's (emacs-files-gnu.el).

(when (emacs-mode-builtins--install-function-p 'make-mode-line-mouse-map)
  (defalias 'make-mode-line-mouse-map
    #'emacs-mode-builtins--make-mode-line-mouse-map))

(when (emacs-mode-builtins--install-function-p 'substitute-command-keys)
  (defalias 'substitute-command-keys
    #'emacs-mode-builtins--substitute-command-keys-reduced))

(emacs-mode-builtins--define-noop-mode
 global-hl-line-mode
 "Headless no-op compatibility stub for `global-hl-line-mode'.")

(emacs-mode-builtins--define-noop-mode
 global-so-long-mode
 "Headless no-op compatibility stub for `global-so-long-mode'.")

;;;; --- macro bridge --------------------------------------------------

(when (emacs-mode-builtins--install-function-p 'define-derived-mode)
  (defmacro define-derived-mode (child parent name &optional doc &rest body)
    "Track H bridge: delegates to `emacs-mode-define-derived-mode'.

Built without backquote syntax on purpose (Doc 33 §8 item 221): the
standalone NeLisp reader's macro system does not correctly invoke a
user-defined macro whose expansion-producing body is a backquote
template.  See `emacs-mode-define-derived-mode' for the fuller note."
    (append (list 'emacs-mode-define-derived-mode child parent name doc)
            body)))

;;;; --- simple.el: special-mode / special-mode-map ----------------------

;; T62: `special-mode'/`special-mode-map' had only an fboundp/boundp-guarded
;; on-demand definition (the magit bridge special-mode helper)
;; inside `src/nelisp-emacs-magit-bridge.el', which is not on the default
;; boot path.  The load matrix hit `(void-variable special-mode-map)' for
;; `diff-hl' (which requires real Emacs `vc-dir'/`log-view', both of which
;; derive their own major modes from `special-mode').  This block ports
;; the same real Emacs `simple.el' parent mode to the default boot path:
;; keymap bindings and `mode-class' property copied verbatim from
;; `vendor/emacs-lisp/simple.el' (real Emacs binds these via
;; `defvar-keymap', which this substrate's Track H bridge lacks -- plain
;; `define-key' calls bind the same keys to the same commands).
;; `special-mode-map' is declared *before* calling the bridged
;; `define-derived-mode' so the macro's own `(unless (boundp 'special-mode-map)
;; ...)' auto-declaration sees a real value already bound and leaves it
;; alone, matching real Emacs's own "existing value wins" contract.
(when (emacs-mode-builtins--install-function-p 'special-mode)
  (unless (boundp 'special-mode-map)
    (defvar special-mode-map
      (let ((map (make-sparse-keymap)))
        (when (fboundp 'suppress-keymap) (suppress-keymap map))
        (define-key map "q" 'quit-window)
        (define-key map " " 'scroll-up-command)
        (define-key map "\d" 'scroll-down-command)
        (define-key map "?" 'describe-mode)
        (define-key map "h" 'describe-mode)
        (define-key map ">" 'end-of-buffer)
        (define-key map "<" 'beginning-of-buffer)
        (define-key map "g" 'revert-buffer)
        map)
      "Keymap for `special-mode'.
Ported from real Emacs `simple.el' -- see the comment above this block."))
  (put 'special-mode 'mode-class 'special)
  (define-derived-mode special-mode nil "Special"
    "Parent major mode from which special major modes should inherit.

A special major mode is intended to view specially formatted data
rather than files.  These modes usually use read-only buffers."
    (setq buffer-read-only t)))

(provide 'emacs-mode-builtins)

;;; emacs-mode-builtins.el ends here

;; The early keymap substrate may have installed `special-mode-map' before
;; the final `suppress-keymap' implementation was available.  Keep its
;; GNU suppressed bindings correct even when the map already exists.
(when (and (boundp 'special-mode-map) (keymapp special-mode-map))
  (define-key special-mode-map [remap self-insert-command] 'undefined)
  (define-key special-mode-map "-" 'negative-argument)
  (let ((key ?0))
    (while (<= key ?9)
      (define-key special-mode-map (char-to-string key) 'digit-argument)
      (setq key (1+ key)))))

(defun emacs-mode-builtins--ensure-cc-syntax-state ()
  "Create the CC syntax progress slot after mode-specific setup."
  (when (and (memq major-mode '(c-mode java-mode pike-mode c++-mode objc-mode idl-mode))
             (boundp 'syntax-propertize--done)
             (not (local-variable-p 'syntax-propertize--done)))
    (make-local-variable 'syntax-propertize--done)))

(when (fboundp 'add-hook)
  (add-hook 'c-mode-common-hook
            #'emacs-mode-builtins--ensure-cc-syntax-state))

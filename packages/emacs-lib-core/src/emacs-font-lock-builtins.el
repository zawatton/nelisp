;;; emacs-font-lock-builtins.el --- Unprefixed font-lock bridges  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Track K (2026-05-03) — Layer 2 γ-deeper.
;;
;; Bridges the Emacs core *unprefixed* font-lock surface to the
;; prefixed substrate in `emacs-font-lock.el'.  Function definitions
;; use a host-aware install gate: host Emacs keeps its font-lock.el
;; implementation, while standalone NeLisp overwrites bootstrap stubs
;; with the real font-lock substrate.
;;
;; Bridged today:
;;   - font-lock-mode                           (function)
;;   - font-lock-fontify-region                 (function)
;;   - font-lock-fontify-buffer                 (function)
;;   - font-lock-unfontify-region               (function)
;;   - font-lock-unfontify-buffer               (function)
;;   - font-lock-default-fontify-region         (function)
;;   - font-lock-add-keywords                   (function)
;;   - font-lock-remove-keywords                (function)
;;   - font-lock-set-defaults                   (function)
;;   - font-lock-specified-p                    (function)
;;   - jit-lock-register                        (function)
;;   - jit-lock-unregister                      (function)
;;
;; State variables (`unless (boundp ...)'):
;;   - font-lock-defaults
;;   - font-lock-keywords
;;   - font-lock-keywords-only
;;   - font-lock-keywords-case-fold-search
;;   - font-lock-syntax-table
;;   - font-lock-multiline
;;   - font-lock-set-defaults
;;   - font-lock-major-mode
;;   - char-property-alias-alist
;;   - jit-lock-functions
;;
;; Standard face names (`font-lock-keyword-face' etc) are registered
;; by the substrate at load-time — no further wiring needed here.

;;; Code:

(require 'emacs-font-lock)

(defvar nelisp--chartab-lisp-epoch)
(defvar emacs-buffer-builtins--syntax-property-query-cache)
(declare-function emacs-buffer-builtins--syntax-property-query-around
                  "emacs-buffer-builtins"
                  (find start end prop value &optional object))
(declare-function nelisp--char-table-epoch "nelisp-stdlib-prelude" ())
(declare-function nelisp-syntax-table-properties-p "nelisp-stdlib-prelude"
                  (&optional include-overlays))

(defvar emacs-font-lock-builtins--syntax-delimiter-cache nil
  "Last effective syntax table, char-table mutation epoch, and result.")

(defvar emacs-font-lock-builtins--default-syntactic-fontifier nil
  "GNU syntactic fontifier present when the region shortcut was installed.")

(defvar emacs-font-lock-builtins--shared-syntactic-fontifier nil
  "Buffer-local shortcut that forwards to the default syntactic fontifier.")

(defvar emacs-font-lock-builtins--shared-region-fontifier nil
  "Buffer-local cache wrapper that forwards to the default region fontifier.")

(defun emacs-font-lock-builtins--advise-local-fontifier
    (variable stock function cache)
  "Add FUNCTION around local VARIABLE, reusing CACHE for the STOCK default."
  (cond
   ((and (eq (symbol-value variable) stock)
         (not (local-variable-p variable)))
    (let ((wrapper (symbol-value cache)))
      (if wrapper
          (set (make-local-variable variable) wrapper)
        ;; The wrapper forwards to the current default. Adding other advice
        ;; builds a new chain for the buffer that added it.
        (add-function :around (local variable) function)
        (set cache (symbol-value variable)))))
   ((not (advice-function-member-p function (symbol-value variable)))
    (add-function :around (local variable) function))))

(defun emacs-font-lock-builtins--no-syntax-delimiters-p (table)
  "Return non-nil when TABLE cannot start a string or comment."
  (let* ((epoch (+ nelisp--chartab-lisp-epoch (nelisp--char-table-epoch)))
         (cached emacs-font-lock-builtins--syntax-delimiter-cache))
    (if (and (eq table (car cached)) (eql epoch (cadr cached)))
        (cddr cached)
      (let ((safe
             (not
              (catch 'syntax-delimiter
                (map-char-table
                 (lambda (_key entry)
                   (let ((code (car-safe entry)))
                     ;; Classes 7, 11, 14 and 15 start strings and comments.
                     ;; Bits 16 and 17 mark two-character comment openers.
                     (when (or (not (integerp code))
                               (memq (logand code 255) '(7 11 14 15))
                               (/= 0 (logand code #x30000)))
                       (throw 'syntax-delimiter t))))
                 table)
                nil))))
        (setq emacs-font-lock-builtins--syntax-delimiter-cache
              (cons table (cons (+ nelisp--chartab-lisp-epoch
                                   (nelisp--char-table-epoch))
                                safe)))
        safe))))

(defun emacs-font-lock-builtins--skip-empty-syntax-scan
    (fontify start end &optional loudly)
  "Skip FONTIFY when syntax cannot produce a face between START and END."
  (if (and (eq (default-value 'font-lock-fontify-syntactically-function)
               'font-lock-default-fontify-syntactically)
           (eq (symbol-function 'font-lock-default-fontify-syntactically)
               emacs-font-lock-builtins--default-syntactic-fontifier)
           (not loudly)
           (not comment-start)
           (not syntax-begin-function)
           (memq syntax-propertize-function '(nil ignore))
           (not (and parse-sexp-lookup-properties
                     (nelisp-syntax-table-properties-p)))
           (integerp start) (integerp end)
           (<= (point-min) start end (point-max))
           (emacs-font-lock-builtins--no-syntax-delimiters-p
            (or syntax-ppss-table (syntax-table))))
      (progn
        (syntax-propertize end)
        (goto-char end)
        nil)
    (funcall fontify start end loudly)))

(defun emacs-font-lock-builtins--enable-text-syntax-shortcut ()
  "Install the syntax shortcut on the current text buffer's fontifier."
  (when (eq font-lock-fontify-syntactically-function
            'font-lock-default-fontify-syntactically)
    (emacs-font-lock-builtins--advise-local-fontifier
     'font-lock-fontify-syntactically-function
     'font-lock-default-fontify-syntactically
     #'emacs-font-lock-builtins--skip-empty-syntax-scan
     'emacs-font-lock-builtins--shared-syntactic-fontifier)))

(defun emacs-font-lock-builtins--cache-keyword-syntax
    (fontify start end &optional loudly)
  "Run FONTIFY with a syntax property cache for keyword-only highlighting."
  (if (and font-lock-keywords-only
           (not (advice-member-p
                 #'emacs-buffer-builtins--syntax-property-query-around
                 'text-property-not-all)))
      (let (emacs-buffer-builtins--syntax-property-query-cache)
        (unwind-protect
            (progn
              ;; Outside this pass the primitive can use its direct call path.
              (save-match-data
                (advice-add 'text-property-not-all :around
                            #'emacs-buffer-builtins--syntax-property-query-around
                            '((depth . 100))))
              (funcall fontify start end loudly))
          (save-match-data
            (advice-remove 'text-property-not-all
                           #'emacs-buffer-builtins--syntax-property-query-around))))
    (funcall fontify start end loudly)))

(defun emacs-font-lock-builtins--enable-org-syntax-cache ()
  "Install the keyword syntax cache on the current Org buffer's fontifier."
  (emacs-font-lock-builtins--advise-local-fontifier
   'font-lock-fontify-region-function 'font-lock-default-fontify-region
   #'emacs-font-lock-builtins--cache-keyword-syntax
   'emacs-font-lock-builtins--shared-region-fontifier))

;;;; --- function bridges -----------------------------------------------

(defun emacs-font-lock-builtins--function-cell-live-p (symbol)
  "Return non-nil when SYMBOL has a usable function cell."
  (and (fboundp symbol)
       (let ((function (condition-case nil
                           (symbol-function symbol)
                         (error nil))))
         (and function
              (not (eq function 'nelisp--unbound-marker))))))

(defun emacs-font-lock-builtins--install-function-p (symbol)
  "Return non-nil when SYMBOL should be installed as an unprefixed bridge.
`(not (boundp \\='emacs-version))' alone is not a reliable standalone
signal (the NeLisp reader binds `emacs-version' too), and `(get symbol
\\='emacs-stub-bulk)' only catches names `emacs-stub-bulk.el''s own
dolist tagged -- it misses names such as `font-lock-mode'/
`font-lock-fontify-buffer' that `emacs-stub.el' defines individually
and untagged, which load first and would otherwise permanently look
\"live\" to `emacs-font-lock-builtins--function-cell-live-p' and win
over this bridge.  Force install unconditionally on standalone via a
NeLisp-only primitive, matching the char-table standalone predicate in
`emacs-char-table.el'."
  (and
   ;; GNU font-core.el / font-lock.el own these when native buffers own
   ;; buffers; the ec bridge would read the wrong buffer layer.
   (not (and (string-match-p "\\`\\(?:font-lock\\|jit-lock\\)-"
                             (symbol-name symbol))
             (or (fboundp 'nl-write-file)
                 (fboundp 'nelisp--write-stdout-bytes))
             (boundp 'emacs-buffer-builtins--ec-owns-buffers)
             (not emacs-buffer-builtins--ec-owns-buffers)))
   (or (fboundp 'nl-write-file)
      (fboundp 'nelisp--write-stdout-bytes)
      (not (boundp 'emacs-version))
      (get symbol 'emacs-stub-bulk)
      (not (emacs-font-lock-builtins--function-cell-live-p symbol)))))

(when (emacs-font-lock-builtins--install-function-p 'font-lock-mode)
  (defalias 'font-lock-mode #'emacs-font-lock-mode))

(when (emacs-font-lock-builtins--install-function-p 'font-lock-fontify-region)
  (defalias 'font-lock-fontify-region #'emacs-font-lock-fontify-region))

(when (emacs-font-lock-builtins--install-function-p 'font-lock-fontify-buffer)
  (defalias 'font-lock-fontify-buffer #'emacs-font-lock-fontify-buffer))

(when (emacs-font-lock-builtins--install-function-p 'font-lock-unfontify-region)
  (defalias 'font-lock-unfontify-region #'emacs-font-lock-unfontify-region))

(when (emacs-font-lock-builtins--install-function-p 'font-lock-unfontify-buffer)
  (defalias 'font-lock-unfontify-buffer #'emacs-font-lock-unfontify-buffer))

(when (emacs-font-lock-builtins--install-function-p 'font-lock-default-fontify-region)
  (defalias 'font-lock-default-fontify-region
    #'emacs-font-lock-default-fontify-region))

(when (emacs-font-lock-builtins--install-function-p 'font-lock-add-keywords)
  (defalias 'font-lock-add-keywords #'emacs-font-lock-add-keywords))

(when (emacs-font-lock-builtins--install-function-p 'font-lock-remove-keywords)
  (defalias 'font-lock-remove-keywords #'emacs-font-lock-remove-keywords))

(when (emacs-font-lock-builtins--install-function-p 'font-lock-set-defaults)
  (defalias 'font-lock-set-defaults #'emacs-font-lock-set-defaults))

(when (emacs-font-lock-builtins--install-function-p 'font-lock-specified-p)
  (defun font-lock-specified-p (mode)
    "Return non-nil when font-lock has defaults or active keywords.
This is the subset of vendor `font-lock.el' needed by `font-core.el'
when it is loaded without the full font-lock implementation."
    (or font-lock-defaults
        (and (boundp 'font-lock-keywords)
             font-lock-keywords)
        (and mode
             font-lock-set-defaults
             font-lock-major-mode
             (boundp 'major-mode)
             (not (eq font-lock-major-mode major-mode))))))

(when (emacs-font-lock-builtins--install-function-p 'jit-lock-register)
  (defalias 'jit-lock-register #'emacs-font-lock-jit-lock-register))

(when (emacs-font-lock-builtins--install-function-p 'jit-lock-unregister)
  (defalias 'jit-lock-unregister #'emacs-font-lock-jit-lock-unregister))

;;;; --- variable bridges ----------------------------------------------

(unless (boundp 'font-lock-defaults)
  (defvar font-lock-defaults nil
    "List of font-lock defaults (KEYWORDS [KEYWORDS-ONLY ...])."))

(unless (boundp 'font-lock-keywords)
  (defvar font-lock-keywords nil
    "Active font-lock keywords list for the current buffer."))

(unless (boundp 'font-lock-keywords-only)
  (defvar font-lock-keywords-only nil
    "If non-nil, syntactic fontification is skipped (keyword-only mode)."))

(unless (boundp 'font-lock-keywords-case-fold-search)
  (defvar font-lock-keywords-case-fold-search nil
    "If non-nil, font-lock keyword regexps use case-insensitive matching."))

(unless (boundp 'font-lock-syntax-table)
  (defvar font-lock-syntax-table nil
    "Syntax table to use for font-lock fontification, or nil."))

(unless (boundp 'font-lock-multiline)
  (defvar font-lock-multiline nil
    "If non-nil, multiline font-lock matches are supported."))

(unless (boundp 'font-lock-set-defaults)
  (defvar font-lock-set-defaults nil
    "Non-nil when `font-lock-set-defaults' has run for the current buffer."))

(unless (boundp 'font-lock-major-mode)
  (defvar font-lock-major-mode nil
    "Major mode for which font-lock defaults were last installed."))

(unless (boundp 'char-property-alias-alist)
  (defvar char-property-alias-alist nil
    "Alist mapping character properties to their aliases."))

;; GNU textprop.c DEFVAR_LISP: special, default nil.  The native
;; `forward-word' leaf and `get-char-property' fallback read it, and a
;; `let' of it must bind dynamically (a lexical binding would hide it).
(unless (boundp 'default-text-properties)
  (defvar default-text-properties nil
    "Property-list used as default props for all characters."))

(unless (boundp 'jit-lock-functions)
  (defvar jit-lock-functions nil
    "Functions registered for jit-lock fontification."))

(unless (boundp 'font-lock-comment-face)
  (defvar font-lock-comment-face 'font-lock-comment-face))
(unless (boundp 'font-lock-string-face)
  (defvar font-lock-string-face 'font-lock-string-face))
(unless (boundp 'font-lock-keyword-face)
  (defvar font-lock-keyword-face 'font-lock-keyword-face))
(unless (boundp 'font-lock-function-name-face)
  (defvar font-lock-function-name-face 'font-lock-function-name-face))
(unless (boundp 'font-lock-variable-name-face)
  (defvar font-lock-variable-name-face 'font-lock-variable-name-face))
(unless (boundp 'font-lock-type-face)
  (defvar font-lock-type-face 'font-lock-type-face))
(unless (boundp 'font-lock-constant-face)
  (defvar font-lock-constant-face 'font-lock-constant-face))
(unless (boundp 'font-lock-builtin-face)
  (defvar font-lock-builtin-face 'font-lock-builtin-face))
(unless (boundp 'font-lock-warning-face)
  (defvar font-lock-warning-face 'font-lock-warning-face))
(unless (boundp 'font-lock-doc-face)
  (defvar font-lock-doc-face 'font-lock-doc-face))

(unless (boundp 'global-font-lock-mode)
  (defvar global-font-lock-mode nil
    "Headless no-op global font-lock toggle state."))

(when (emacs-font-lock-builtins--install-function-p 'global-font-lock-mode)
  (defalias 'global-font-lock-mode #'ignore))

(defvar emacs-font-lock-builtins--default-flush nil)

(defun emacs-font-lock-builtins--flush-elisp-buffers (&optional file)
  ;; The GNU after-load hook asks every buffer about its mode even when
  ;; `font-lock-flush' would immediately return.  Check those inexpensive
  ;; buffer-local conditions first.  A replacement or advice on the flush
  ;; function must still receive the same calls as the GNU hook.
  (when (or (not load-in-progress) file)
    (let ((standard (eq (symbol-function 'font-lock-flush)
                        emacs-font-lock-builtins--default-flush)))
      (dolist (buf (buffer-list))
        (with-current-buffer buf
          (when (and (or (not standard)
                         (not (boundp 'font-lock-support-mode))
                         (not (boundp 'font-lock-mode))
                         (and font-lock-mode
                              (or (not (boundp 'font-lock-fontified))
                                  font-lock-fontified)))
                     (derived-mode-p 'emacs-lisp-mode)
                     font-lock-support-mode)
            (font-lock-flush)
            (setq standard (eq (symbol-function 'font-lock-flush)
                                emacs-font-lock-builtins--default-flush))))))))

(defun emacs-font-lock-builtins--no-local-bindings-p (symbol)
  "Whether SYMBOL has no explicit buffer-local cells in the runtime."
  (and (fboundp 'nelisp-buffer-local--redirect)
       (let ((redirect (nelisp-buffer-local--redirect symbol)))
         (or (null redirect) (null (aref redirect 1))))))

(defun emacs-font-lock-builtins--flush-elisp-buffers-if-active (&optional file)
  ;; When no buffer has enabled Font Lock, the normal font-lock-flush
  ;; cannot do anything.  Check the default and the local-cell registry
  ;; once, without selecting each buffer.  Any local cell (including a
  ;; void one), or a user-supplied flush, requires the full hook.
  (unless (and (eq (symbol-function 'font-lock-flush)
                   emacs-font-lock-builtins--default-flush)
               (boundp 'font-lock-mode)
               (not font-lock-mode)
               (not (default-value 'font-lock-mode))
               (emacs-font-lock-builtins--no-local-bindings-p 'font-lock-mode)
               (boundp 'font-lock-support-mode)
               (emacs-font-lock-builtins--no-local-bindings-p 'font-lock-support-mode))
    (emacs-font-lock-builtins--flush-elisp-buffers file)))

(provide 'emacs-font-lock-builtins)

;;; emacs-font-lock-builtins.el ends here

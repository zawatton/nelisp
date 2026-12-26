;;; emacs-vars.el --- NeLisp port of Emacs C core globals.c defvars  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Phase 1.6 — Layer 2.
;;
;; Establishes the small set of Emacs C-core global variables that
;; library code routinely references at load time
;; (`user-emacs-directory', `temporary-file-directory', `system-type',
;; `locale-coding-system', `exec-path', `file-name-handler-alist').
;; Phase 1.6 hard-codes sensible defaults
;; rooted at "~/" + "/tmp/" + 'gnu/linux + 'utf-8.  Phase 2 will
;; resolve dynamically once `getenv' is wired through NeLisp's
;; syscall extension and OS introspection lands.

;;; Code:

(unless (boundp 'user-emacs-directory)
  (defvar user-emacs-directory "~/.emacs.d/"
    "Polyfill: NeLisp standalone fallback for Emacs' user-emacs-directory."))

(unless (boundp 'site-run-file)
  (defvar site-run-file "site-start"
    "File containing site-wide run-time initializations (GNU lread.c default).
Tramp's persistent-cache setting reads `(or init-file-user site-run-file)'
at load time, so the variable must exist before net/tramp-cache.el loads."))

(defvar before-init-time nil "Time at which startup initialization began.")
(defvar after-init-time nil "Time at which startup initialization finished.")
(defvar initial-environment nil "Environment inherited at process startup.")
(defvar command-line-args nil "Arguments passed to the process at startup.")
(defvar noninteractive nil "Non-nil in a batch session.")
(defvar top-level nil "Lisp form to evaluate when entering the top level.")
(defvar internal--top-level-message "Back to top level")
(defvar eol-mnemonic-undecided ":")
(defvar eol-mnemonic-unix ":")
(defvar eol-mnemonic-dos "(DOS)")
(defvar eol-mnemonic-mac "(Mac)")
(defvar charset-map-path nil "Directories containing charset maps.")
(defvar shared-game-score-directory nil)
(defvar auto-save-list-file-name nil)
(defvar memory-signal-data nil)

(unless (boundp 'temporary-file-directory)
  (defvar temporary-file-directory "/tmp/"
    "Polyfill: NeLisp standalone fallback for Emacs' temporary-file-directory."))
;; `temporary-file-directory` is a directory name, including its trailing
;; separator.  The runtime may initialize it from TMPDIR without that separator.
(when (stringp temporary-file-directory)
  (setq temporary-file-directory
        (file-name-as-directory temporary-file-directory)))
;; GNU files.el declares this with defcustom, so `standard-value` holds the
;; default form.  net/tramp-compat.el evaluates it at load time:
;; (eval (car (get 'temporary-file-directory 'standard-value)) t).
(unless (get 'temporary-file-directory 'standard-value)
  (put 'temporary-file-directory 'standard-value
       '((file-name-as-directory
          (cond ((memq system-type '(ms-dos windows-nt))
                 (or (getenv "TEMP") (getenv "TMPDIR") (getenv "TMP") "c:/temp"))
                (t (or (getenv "TMPDIR") (getenv "TMP") (getenv "TEMP") "/tmp")))))))
;; GNU startup derives this from the Lisp source path in load-path.
(unless (boundp 'lisp-directory)
  (defvar lisp-directory nil))
(when (and (not lisp-directory)
           (boundp 'load-path)
           (fboundp 'locate-file)
           (fboundp 'get-load-suffixes))
  (let ((subr (locate-file "subr" load-path (get-load-suffixes))))
    (when subr
      (setq lisp-directory
            (file-truename (file-name-directory subr))))))

;; Tramp evaluates the standard value to find a local directory even
;; when the live variable has been customized.
(unless (get 'temporary-file-directory 'standard-value)
  (put 'temporary-file-directory 'standard-value
       '((file-name-as-directory
          (or (getenv "TMPDIR") (getenv "TMP") (getenv "TEMP") "/tmp")))))

;; Defaults installed by GNU's generated loaddefs before their providers
;; load.  The compiled initializers can refer to them directly.
(defvar diff-command "diff")
(defvar savehist-mode nil)
(defvar save-place-mode nil)

(unless (boundp 'locale-coding-system)
  (defvar locale-coding-system 'utf-8
    "Polyfill: NeLisp standalone forces utf-8."))

(unless (boundp 'system-type)
  (defvar system-type 'gnu/linux
    "Polyfill: NeLisp standalone defaults to gnu/linux.
Override per-host once `system-type' detection lands."))

(unless (boundp 'path-separator)
  (defvar path-separator ":"
    "Polyfill: Unix path list separator."))

(unless (boundp 'exec-path)
  (defvar exec-path '("/usr/local/bin" "/usr/bin" "/bin")
    "Polyfill: executable search path."))

(unless (boundp 'exec-suffixes)
  (defvar exec-suffixes nil
    "Polyfill: executable filename suffixes.
Unix-like systems do not need additional suffixes."))

(unless (boundp 'file-name-handler-alist)
  (defvar file-name-handler-alist nil
    "Polyfill: file-name handler registry."))

(unless (boundp 'load-in-progress)
  (defvar load-in-progress nil
    "Non-nil while Emacs is loading a Lisp file.
The standalone loader does not yet dynamically bind this C-core variable;
the nil default lets source-only packages distinguish loading from byte
compilation without signaling `void-variable'."))

(unless (boundp 'inhibit-file-name-handlers)
  (defvar inhibit-file-name-handlers nil
    "Polyfill: dynamically inhibited file-name handlers."))

(unless (boundp 'inhibit-file-name-operation)
  (defvar inhibit-file-name-operation nil
    "Polyfill: file operation whose handlers are dynamically inhibited."))

(unless (boundp 'pre-redisplay-function)
  (defvar pre-redisplay-function #'ignore
    "Polyfill: function run just before redisplay.
Standalone NeLisp starts with Emacs' C bootstrap sentinel so
vendor simple.el can replace it with its Elisp dispatcher."))

(unless (boundp 'dnd-protocol-alist)
  (defvar dnd-protocol-alist nil
    "Polyfill: drag-and-drop protocol handlers.
Standalone has no GUI drag-and-drop source; Org/Dired may still append local
handlers during mode activation."))

(unless (boundp 'menu-bar-final-items)
  (defvar menu-bar-final-items nil
    "Polyfill: menu-bar keys that should appear after ordinary menu items.
Emacs preloads this variable; standalone NeLisp starts with no final items."))

(unless (boundp 'gc-cons-threshold)
  (defvar gc-cons-threshold 800000
    "Bytes of consing between garbage collections (Doc 06 A2 compat default).
Settable by callers that tune GC; the standalone runtime collects at form
boundaries."))

(unless (boundp 'gc-cons-percentage)
  (defvar gc-cons-percentage 0.1
    "Portion of heap growth that triggers a GC (Doc 06 A2 compat default)."))

(unless (boundp 'most-positive-fixnum)
  (defvar most-positive-fixnum 2305843009213693951
    "Largest fixnum value exposed to Elisp compatibility code."))

(unless (boundp 'most-negative-fixnum)
  (defvar most-negative-fixnum -2305843009213693952
    "Smallest fixnum value exposed to Elisp compatibility code."))

(provide 'emacs-vars)

;;; emacs-vars.el ends here

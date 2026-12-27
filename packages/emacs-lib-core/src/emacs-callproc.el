;;; emacs-callproc.el --- NeLisp port of Emacs C core callproc.c env API  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Phase 1.6 — Layer 2.
;;
;; Ports `getenv' / `setenv' / `process-environment' from Emacs C
;; core's `callproc.c'.  The bridge first honors the elisp
;; `process-environment' overlay, then falls through to NeLisp core
;; environment data (`nelisp--environment'), and finally to NeLisp
;; syscall/runtime getenv backends.

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- getenv/setenv share the process environment with the bridge.
;;; Code:

(when (fboundp 'nl-ffi-call)
  (defvar process-environment nil
    "List of `KEY=VALUE' strings used as the elisp environment overlay."))

(declare-function nl-syscall-getenv "nelisp-runtime" (variable))
(declare-function nelisp-sys-getenv "nelisp-sys" (variable))
(declare-function rdf "nelisp-runtime" (file))

(defconst emacs-callproc--sys-getenv-functions
  '(nelisp-sys-getenv nl-syscall-getenv)
  "Candidate NeLisp runtime getenv functions, in preferred order.")

(defvar emacs-callproc--sys-getenv-active nil
  "Non-nil while `emacs-callproc--sys-getenv' is inside a backend call.")

(defvar emacs-callproc--runtime-getenv
  (and (fboundp 'getenv) (symbol-function 'getenv))
  "The runtime's own `getenv', captured before this file overrides it.
The NeLisp v1.2.0 reader binds a native `getenv' under the Emacs name
and has neither `nelisp-sys-getenv' nor `nl-syscall-getenv', so without
this capture the override below answered nil for every real variable
once Layer 2 was up: anvil's ANVIL_TOOL_MODULES / ANVIL_WORKLOG_DB
never reached the modules that read them (measured 2026-09-04,
windows-x86_64).  `defvar' keeps the first capture across reloads, so
the value is never this file's own override.")

(defun emacs-callproc--lookup-process-environment (variable)
  "Return VARIABLE from `process-environment', or nil when absent."
  (let ((cur process-environment)
        (prefix (concat variable "="))
        (prefix-len 0)
        (found nil)
        (result nil))
    (setq prefix-len (length prefix))
      (while (and cur (not found))
        (let ((entry (car cur)))
          ;; gnu562: the first character and the `=' are tested before the
          ;; substring, so most entries cost two `aref's, not a copy.
          (if (and (stringp entry)
                 (>= (length entry) prefix-len)
                 (eq (aref entry 0) (aref prefix 0))
                 (eq (aref entry (1- prefix-len)) ?=)
                 (equal (substring entry 0 prefix-len) prefix))
            (progn (setq result (substring entry prefix-len))
                   (setq found t))))
      (setq cur (cdr cur)))
    result))

(defun emacs-callproc--lookup-core-environment (variable)
  "Return VARIABLE from `nelisp--environment', or nil when absent.
Non-alist members and non-string keys/values are ignored."
  (let ((env (and (boundp 'nelisp--environment)
                  (symbol-value 'nelisp--environment)))
        (result nil)
        (found nil)
        (cur nil))
    ;; gnu562: `assoc' answers the common cases natively: no entry with
    ;; that name (nil), or a first such entry with a string value.  Any
    ;; other shape takes the loop below, unchanged.
    (let ((hit (and (stringp variable) (listp env) (assoc variable env))))
      (cond ((null hit) (when (stringp variable) (setq env nil)))
            ((stringp (cdr hit)) (setq result (cdr hit) found t env nil))))
    (when (and (listp env) (not found))
      (setq cur env)
      (while (and cur (not found))
        (let ((entry (car cur)))
          (when (and (consp entry)
                     (stringp (car entry))
                     (stringp (cdr entry))
                     (string= (car entry) variable))
            (setq result (cdr entry))
            (setq found t)))
        (setq cur (cdr cur))))
    result))

(defun emacs-callproc--sys-getenv (variable)
  "Return VARIABLE from a NeLisp getenv primitive, or nil if unavailable."
  (unless emacs-callproc--sys-getenv-active
    (let ((emacs-callproc--sys-getenv-active t))
      ;; gnu562: a plain loop, no catch: usually none of these functions
      ;; is defined and the catch frame was most of this call's cost.
      (or (let ((fns emacs-callproc--sys-getenv-functions) (found nil))
            (while (and fns (not found))
              (let ((fn (car fns)))
                (when (fboundp fn)
                  (let ((value (condition-case nil
                                   (funcall fn variable)
                                 (error nil))))
                    (when (stringp value)
                      (setq found value)))))
              (setq fns (cdr fns)))
            found)
          ;; Last: the runtime's own `getenv' (see the defvar above).
          ;; Deliberately throw-free: inside a network-process filter
          ;; driven by nelisp's process adapter, a `throw' out of this
          ;; function surfaced as an unrelated stale `wrong-type-argument
          ;; processp' error and took the daemon down (measured 2026-09-04
          ;; on the v1.2.0 reader, Linux and Windows; see anvil's
          ;; server-loop).
          (and (functionp emacs-callproc--runtime-getenv)
               (let ((value (condition-case nil
                                (funcall emacs-callproc--runtime-getenv variable)
                              (error nil))))
                 (and (stringp value) value)))))))

(defun emacs-callproc-getenv (variable &optional frame)
  "Look VARIABLE up in the elisp overlay, core env, then the runtime env."
  (ignore frame)
  (let ((value (or (emacs-callproc--lookup-process-environment variable)
                   (emacs-callproc--lookup-core-environment variable)
                   (emacs-callproc--sys-getenv variable))))
    ;; Match GNU env.el's decoding for multibyte buffers.
    (if (and value enable-multibyte-characters
             (not (multibyte-string-p value)))
        (decode-coding-string value locale-coding-system)
      value)))

;; On the standalone reader the prelude already defines a `getenv' that
;; reads its own (empty) `nelisp--environment', so an `unless fboundp'
;; guard would keep that broken lookup even though we seed
;; `process-environment' from /proc/self/environ below.  Install our
;; `process-environment'-based getenv whenever the reader file primitive
;; `rdf' is present (= standalone); on host Emacs (`rdf' unbound) only
;; when getenv is missing, so the C builtin is never clobbered.
(when (fboundp 'nl-ffi-call)
  (when (or (not (fboundp 'getenv)) (fboundp 'rdf))
(defun getenv (&rest arguments)
  "Polyfill: look VARIABLE up in the NeLisp-compatible environment."
  (interactive (list (read-envvar-name "Get environment variable: " t)))
  (unless (<= 1 (length arguments) 2)
    (signal 'wrong-number-of-arguments (list (cons 1 2) (length arguments))))
  (emacs-callproc-getenv (car arguments) (cadr arguments)))))

;; Same reader/host split as getenv above: keep setenv writing to the
;; `process-environment' overlay that our getenv reads.
(when (fboundp 'nl-ffi-call)
  (when (or (not (fboundp 'setenv)) (fboundp 'rdf))
    (defun setenv (&rest arguments)
  "Polyfill: update `process-environment' with VARIABLE and VALUE.
Returns VALUE.  SUBSTITUTE-ENV-VARS is accepted for Emacs API parity."
  (unless (<= 1 (length arguments) 3)
    (signal 'wrong-number-of-arguments (list (cons 1 3) (length arguments))))
  (let ((variable (car arguments))
        (value (cadr arguments))
        (substitute-env-vars (caddr arguments)))
  (unless (stringp variable)
    (signal 'wrong-type-argument (list 'stringp variable)))
  (when (and value substitute-env-vars)
    (setq value (substitute-env-vars value)))
  (when (multibyte-string-p variable)
    (setq variable (encode-coding-string variable locale-coding-system)))
  (when (and value (multibyte-string-p value))
    (setq value (encode-coding-string value locale-coding-system)))
  (when (string-match "=" variable)
    (error "Environment variable name ‘%s’ contains ‘=’" variable))
  (let ((prefix (concat variable "="))
        (scan process-environment)
        found)
    (while (and scan (stringp (car scan)) (not found))
      (let ((entry (car scan)))
        (if (or (string= entry variable)
                (string-prefix-p prefix entry))
            (progn
              (setcar scan (if value (concat prefix value) variable))
              (setq found t))
          (setq scan (cdr scan)))))
    (unless found
      (setq process-environment
            (cons (if value (concat prefix value) variable)
                  process-environment)))
    value)))))


;;;; --- standalone-reader environment seeding --------------------------
;;
;; On nemacs `process-environment' may be empty while startup env is carried
;; by `nelisp--environment', and some getenv backends may be unavailable.
;; The reader does expose a working file reader (`rdf'), so `getenv' --
;; hence `executable-find's PATH walk -- still has overlay fallback through
;; `process-environment' on Linux `/proc/self/environ' entries when empty.
;; so we seed `process-environment' once from Linux `/proc/self/environ'
;; (NUL-separated `KEY=VALUE' entries).  Inert on host Emacs, where
;; `process-environment' is already populated and `rdf' is unbound.

(defconst emacs-callproc--proc-self-environ "/proc/self/environ"
  "Linux pseudo-file exposing the process environment (NUL-separated).")

(defun emacs-callproc--split-on-nul (string)
  "Split STRING on NUL (?\\0) bytes, dropping empty substrings."
  (let ((parts nil)
        (start 0)
        (i 0)
        (len (length string)))
    (while (< i len)
      (when (eq (aref string i) 0)
        (when (> i start)
          (setq parts (cons (substring string start i) parts)))
        (setq start (1+ i)))
      (setq i (1+ i)))
    (when (> len start)
      (setq parts (cons (substring string start len) parts)))
    (nreverse parts)))

(defun emacs-callproc--read-proc-environ ()
  "Return the OS environment as a list of `KEY=VALUE' strings, or nil.
Reads Linux `/proc/self/environ' through the standalone reader's `rdf'
primitive.  Returns nil on host Emacs, non-Linux, or when `rdf' or the
pseudo-file is unavailable."
  (when (fboundp 'rdf)
    (let ((raw (condition-case nil
                   (rdf emacs-callproc--proc-self-environ)
                 (error nil))))
      (and (stringp raw) (> (length raw) 0)
           (emacs-callproc--split-on-nul raw)))))

(defun emacs-callproc-populate-process-environment ()
  "Seed `process-environment' from the OS env when it is empty.
No-op when `process-environment' already has entries (= host Emacs) or
no source is available.  Returns the (possibly updated) value."
  (when (null process-environment)
    (let ((env (emacs-callproc--read-proc-environ)))
      (when env
        (setq process-environment env))))
  process-environment)

;; Seed at load time: harmless on host, effective on the standalone reader.
(emacs-callproc-populate-process-environment)


(provide 'emacs-callproc)

;;; emacs-callproc.el ends here

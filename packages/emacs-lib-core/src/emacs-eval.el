;;; emacs-eval.el --- NeLisp port of Emacs C core eval.c data-cell APIs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Phase 1.6 — Layer 2.
;;
;; Ports the function-cell accessors (`defalias', `fset') and the
;; bytecomp hint macro (`declare-function') from Emacs's C core +
;; subr.el.  These are tiny but essential — `defalias' is the
;; runtime equivalent of `defun' for an existing function, and
;; macroexpansion uses it internally.  `declare-function' has no
;; runtime semantics under Emacs either; it is purely a
;; byte-compiler hint, so a no-op macro is the correct port.

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- eval/macro entry points route through the library expander.
;;; Code:

(unless (boundp 'lexical-binding)
  (defvar lexical-binding t
    "Standalone default: evaluated vendor files are treated as lexical."))

;; `fset' — install FUNCTION as the function-cell of SYMBOL.  NeLisp's
;; bootstrap evaluator may not expose this primitive (= function cells
;; are settable only via `defun' at evaluation time).  We approximate by
;; installing a forwarding `defun' that applies FUNCTION to its args.
;;
;; This is NOT a true alias (= the forwarder is a distinct function
;; object) but is observationally equivalent for every caller that just
;; invokes the symbol via `funcall' / `(SYMBOL ARGS...)'.  Callers that
;; inspect `symbol-function' get the forwarder, not FUNCTION — that is a
;; known limitation, called out here so future debugging knows where to
;; look.  Phase 2 will lobby NeLisp to expose true `fset' as a builtin.
(unless (fboundp 'fset)
  (defun fset (symbol function)
    "Polyfill: forward calls to SYMBOL through FUNCTION.
Quote FUNCTION when splicing into the forwarder body so the reader
does not later evaluate it as a bare variable reference (= avoids
`void-variable: null' style failures when FUNCTION is a symbol whose
value cell is unbound but function cell is fine)."
    (eval (list 'defun symbol '(&rest args)
                (list 'apply (list 'quote function) 'args)))
    function))

(unless (and (fboundp 'purecopy)
             (not (get 'purecopy 'emacs-stub-bulk)))
  (defun purecopy (object)
    "Standalone polyfill: return OBJECT unchanged.
NeLisp has no pure storage area, so copying into one has no runtime
effect."
    object)
  (put 'purecopy 'emacs-stub-bulk nil))

;; `declare-function' — Emacs byte-compiler hint, signalling that a
;; function will be defined elsewhere at runtime.  Has no execution
;; semantics under interpreted Elisp.  Implementing as a no-op macro is
;; correct and matches Emacs's own treatment when not byte-compiling.
(unless (fboundp 'declare-function)
  (defmacro declare-function (fn file &optional arglist fileonly)
    "Polyfill: no-op macro (NeLisp standalone has no byte compiler)."
    (ignore fn file arglist fileonly)
    nil))

(when (fboundp 'nl-ffi-call)
  (unless (and (fboundp 'with-local-quit)
               (not (get 'with-local-quit 'emacs-stub-bulk)))
    (defmacro with-local-quit (&rest body)
      "Standalone polyfill: evaluate BODY with quits locally enabled."
      (declare (indent 0) (debug (body)))
      `(condition-case nil
         (let ((inhibit-quit nil))
           ,@body)
       ;; GNU subr.el: request another quit; it is taken at once unless
       ;; quitting is inhibited (the `quit-flag' watcher signals it).
       (quit (setq quit-flag t)
             (eval '(ignore nil) t))))
    (put 'with-local-quit 'emacs-stub-bulk nil)))

(when (fboundp 'nl-ffi-call)
  (unless (and (fboundp 'with-demoted-errors)
               (not (get 'with-demoted-errors 'emacs-stub-bulk)))
    (defmacro with-demoted-errors (format &rest body)
  "Run BODY and demote any errors to simple messages."
  (declare (debug t) (indent 1))
  (let* ((err (make-symbol "err"))
         (orig-body body)
         (orig-format format)
         (format (if (and (stringp format) body) format
                   (prog1 "Error: %S"
                     (if format (push format body)))))
         (exp
          `(condition-case-unless-debug ,err
               ,(macroexp-progn body)
             (error (message ,format ,err) nil))))
    (if (eq orig-body body) exp
      exp)))
    (put 'with-demoted-errors 'emacs-stub-bulk nil)))

(unless (boundp 'after-load-alist)
  (defvar after-load-alist nil
    "Pending `eval-after-load' registrations keyed by feature/file."))

(when (fboundp 'nl-ffi-call)
  (unless (and (fboundp 'eval-after-load)
               (not (get 'eval-after-load 'emacs-stub-bulk)))
    (defun eval-after-load (file form)
      "Standalone polyfill: defer FORM until FILE loads.
This early bootstrap variant records the request in `after-load-alist'.
When FILE is already present in `features' the FORM runs immediately."
      (if (and (symbolp file) (featurep file))
          (eval form)
	(let ((cell (assoc file after-load-alist)))
          (if cell
              (setcdr cell (cons form (cdr cell)))
            (setq after-load-alist
                  (cons (cons file (list form)) after-load-alist)))))
      form)
    (put 'eval-after-load 'emacs-stub-bulk nil)))

(when (fboundp 'nl-ffi-call)
  (unless (and (fboundp 'with-eval-after-load)
               (not (get 'with-eval-after-load 'emacs-stub-bulk)))
    (defmacro with-eval-after-load (file &rest body)
      "Standalone polyfill: register BODY to run after FILE loads."
      (declare (indent 1) (debug (form body)))
      (list 'eval-after-load file (list 'quote (cons 'progn body))))
    (put 'with-eval-after-load 'emacs-stub-bulk nil)))

;; `interactive' — Emacs special form marking a defun as interactively
;; callable + parsing arg-spec for `M-x'.  Under NeLisp standalone there
;; is no interactive call surface; the form serves only as a load-time
;; marker that `defun' has already consumed.  Polyfill as a no-op fn so
;; `(interactive ...)' inside a defun body evaluates to nil harmlessly.
(unless (fboundp 'interactive)
  (defmacro interactive (&rest _args)
    "Polyfill: no-op macro for NeLisp standalone (no interactive call surface).
Must be a macro, not a `defun': a function evaluates its arguments, so
`(interactive (list (read-directory-name ...)))' in a command body would
fire `read-directory-name' and abort in batch (no minibuffer) even when
the command was called programmatically with explicit args.  Expanding to
nil mirrors real Emacs, where `interactive' is a no-op outside
`call-interactively'.  `commandp' / `interactive-form' inspect the literal
body form (pre-expansion), so command-ness is preserved."
    nil))

(defun emacs-eval--autoload-thunk-p (object)
  "Return non-nil when OBJECT is this file's autoload thunk."
  (and (consp object)
       (eq (car object) 'closure)
       (consp (cdr object))
       (assq 'emacs-eval--autoload-thunk (cadr object))))

(defun emacs-eval--autoload-thunk-prop (object prop)
  "Return autoload thunk OBJECT's PROP from its closure environment."
  (let ((cell (and (emacs-eval--autoload-thunk-p object)
                   (assq prop (cadr object)))))
    (cdr cell)))

(defun emacs-eval--autoload-load (function file)
  "Load FILE for autoloaded FUNCTION and return its function cell."
  (load file nil t nil t)
  (let* ((thunk (and (symbolp function)
                     (get function 'emacs-eval--autoload-thunk-object)))
         (definition (and (symbolp function) (symbol-function function))))
    (when (and thunk (eq definition thunk))
      (signal 'error
              (list (format "Autoloading `%s' from %s did not define it"
                            function file))))
    (when (and (symbolp function)
               definition
               (not (eq definition thunk)))
      (put function 'emacs-eval--autoload-thunk-object nil))
    definition))

(unless (fboundp 'autoloadp)
  (defun autoloadp (object)
    "Return non-nil when OBJECT is an autoload object."
    (or (and (consp object) (eq (car object) 'autoload))
        (emacs-eval--autoload-thunk-p object))))

(defun nelisp--defalias-late (symbol definition &optional docstring)
  "Install SYMBOL as a late-bound alias for DEFINITION."
  (ignore docstring)
  (fset symbol definition)
  (when (and (boundp 'nelisp--lh-seg) (or load-file-name nelisp--lh-seg))
    (nelisp--lh-fun symbol))
  symbol)

;; Public entry point for the load-time rewriter in `emacs-load.el'.
(defalias 'nelisp-defalias-late #'nelisp--defalias-late
  "Bind SYMBOL to DEFINITION even when DEFINITION is not yet fbound.
Public name for `nelisp--defalias-late'.")

;; Obsoletion-tracking aliases.  Vendor Emacs Lisp consults the same symbol
;; properties the byte-compiler uses, so keep the metadata even when warning
;; emission itself is not implemented.
(unless (fboundp 'define-obsolete-function-alias)
  (defun define-obsolete-function-alias
      (obsolete-name current-name &optional when docstring)
    "Polyfill: route through `defalias' and record obsoletion metadata."
    (nelisp--defalias-late obsolete-name current-name docstring)
    (put obsolete-name 'byte-obsolete-info
         (list (if (and (consp current-name) (eq (car current-name) 'function))
                   (cadr current-name)
                 current-name)
               nil
               when))
    obsolete-name))

(unless (fboundp 'define-obsolete-variable-alias)
  (defun define-obsolete-variable-alias
      (obsolete-name current-name &optional when docstring)
    "Polyfill: route through `defvaralias' and record obsoletion metadata."
    (if (fboundp 'defvaralias)
        (defvaralias obsolete-name current-name docstring)
      (when (boundp current-name)
        (set obsolete-name (symbol-value current-name))))
    (put obsolete-name 'byte-obsolete-variable (list current-name nil when))
    obsolete-name))

(unless (fboundp 'make-obsolete)
  (defun make-obsolete (obsolete-name current-name &optional when)
    "Polyfill: record function obsoletion metadata."
    (put obsolete-name 'byte-obsolete-info (list current-name nil when))
    obsolete-name))

(unless (fboundp 'make-obsolete-variable)
  (defun make-obsolete-variable (obsolete-name current-name &optional when access-type)
    "Polyfill: record variable obsoletion metadata."
    (put obsolete-name 'byte-obsolete-variable
         (list current-name access-type when))
    obsolete-name))

;; `internal-make-var-non-special' is an Emacs C-core helper used by a
;; few dump/bootstrap files to mark variables as lexically bindable.
;; The standalone declaration registry is shared with the evaluator.

;; `defsubst' — Emacs special form for an inline-hinted function.  The
;; inlining is a byte compiler optimisation; semantically identical to
;; `defun' under interpreted Elisp.
(unless (fboundp 'defsubst)
  (defmacro defsubst (name arglist &rest body)
    "Polyfill: defsubst as plain defun (no inline hint)."
    (cons 'defun (cons name (cons arglist body)))))

;; Compile-time eval markers.  Under interpreted Elisp these usually
;; reduce to BODY.  Vendor `let-when-compile' relies on
;; `macroexpand-all' forcing nested `eval-when-compile' forms while
;; compile-time variables are temporarily bound, so the standalone path
;; returns a quoted constant like host Emacs's macroexpansion does.
(defvar emacs-eval--standalone-compile-time-only-features '(gnus-sum speedbar)
  "Features skipped when required only through `eval-when-compile'.
Org source loads `gnus-sum' this way; pulling the full Gnus summary stack
into standalone NeLisp during interpreted source load is not required for
Org runtime behavior and exceeds the raw loader budget.  GNU info.el loads
`speedbar' this way only for a macro its speedbar support uses; GNU loads
the compiled info.elc, which never loads speedbar.")

(defun emacs-eval--skip-standalone-compile-time-require-p (body)
  "Return the feature when BODY is a compile-time-only require to skip.
See `emacs-eval--standalone-compile-time-only-features'.  The
macroexpansion result (the quoted feature, as `require' returns) is kept
while the require itself is avoided."
  (and (consp body)
       (null (cdr body))
       (consp (car body))
       (eq (car (car body)) 'require)
       (consp (cdr (car body)))
       (consp (car (cdr (car body))))
       (eq (car (car (cdr (car body)))) 'quote)
       (car (memq (car (cdr (car (cdr (car body)))))
                  emacs-eval--standalone-compile-time-only-features))))

(when (or (fboundp 'nl-write-file)
          (not (boundp 'emacs-version))
          (not (stringp emacs-version)))
  (defmacro eval-when-compile (&rest body)
    (let ((skipped (emacs-eval--skip-standalone-compile-time-require-p body)))
      (if skipped
          (list 'quote skipped)
        (list 'quote (eval (cons 'progn body) t))))))

(unless (fboundp 'eval-when-compile)
  (defmacro eval-when-compile (&rest body)
    (let ((skipped (emacs-eval--skip-standalone-compile-time-require-p body)))
      (if skipped
          (list 'quote skipped)
        (list 'quote (eval (cons 'progn body) t))))))

(unless (fboundp 'eval-and-compile)
  (defmacro eval-and-compile (&rest body) (cons 'progn body)))

(unless (fboundp 'macroexp-progn)
  (defun macroexp-progn (body)
    "Return BODY as one expression, preserving side-effect order."
    (cond
     ((null body) nil)
     ((null (cdr body)) (car body))
     (t (cons 'progn body)))))

(unless (fboundp 'macroexp-parse-body)
  (defun macroexp-parse-body (body)
    "Split BODY into declarations and remaining forms.
Return (DECLARATIONS . BODY-FORMS), matching the shape used by Emacs
macro helpers such as `iter-defun'.  A leading docstring and any
following `(declare ...)' forms are treated as declarations."
    (let ((declarations nil)
          (cur body))
      (when (and cur (stringp (car cur)))
        (setq declarations (cons (car cur) declarations))
        (setq cur (cdr cur)))
      (while (and cur (consp (car cur)) (eq (car (car cur)) 'declare))
        (setq declarations (cons (car cur) declarations))
        (setq cur (cdr cur)))
      (cons (nreverse declarations) cur))))

(unless (fboundp 'macroexpand-all)
  (defun macroexpand-all (form &optional _environment)
    "Minimal recursive macro expander for standalone load-time forms.
This handles one macro layer before structural recursion.  That is
still much smaller than Emacs's full macroexp engine, but it is enough
for vendored load-time helpers such as generator.el's `cl-macrolet'
rewrite of `iter-yield'."
    (cond
     ((not (consp form)) form)
     ((eq (car form) 'quote) form)
     ((eq (car form) 'function) form)
     ((eq (car form) 'eval-when-compile)
      (list 'quote (eval (macroexp-progn (cdr form)) t)))
     (t
      (let ((expanded (macroexpand-1 form _environment)))
        (if (not (equal expanded form))
            (macroexpand-all expanded _environment)
          (let ((out nil)
                (cur form))
            (while cur
              (setq out (cons (macroexpand-all (car cur) _environment)
                              out))
              (setq cur (cdr cur)))
            (nreverse out))))))))

;; The threaded macroexpander visits every argument of an eagerly loaded
;; form.  As in the AOT leaf guard, an atom with no local macro environment
;; cannot expand.  Ordinary function heads likewise leave `macroexpand-1'
;; unchanged.  Keep the actual expander for every possible expansion.
(defvar emacs-eval--macroexp-shortcuts-installed nil)

(defmacro emacs-eval--macroexp-unwatched-p (state)
  "Test the two dynamic macroexpander bindings against the watcher registry.
STATE remembers its trapped-symbol list, which is replaced when a symbol is
newly watched or an alias is installed."
  `(let ((trapped (get 'emacs-parity-misc--variable-watchers 'nelisp--trapped)))
     (unless (eq trapped (aref ,state 0))
       (aset ,state 0 trapped)
       (aset ,state 1
             (and (not (memq 'byte-compile-form-stack trapped))
                  (not (memq 'macroexpand-all-environment trapped))
                  (eq (symbol-function 'indirect-variable) (aref ,state 2))
                  (eq (indirect-variable 'byte-compile-form-stack)
                      'byte-compile-form-stack)
                  (eq (indirect-variable 'macroexpand-all-environment)
                      'macroexpand-all-environment))))
     (aref ,state 1)))

(defun emacs-eval--install-macroexp-shortcuts ()
  "Compile guarded shortcuts for the already loaded GNU macroexpander.
Install only during image preparation, before user function replacements."
  (when (and (not emacs-eval--macroexp-shortcuts-installed)
             (featurep 'macroexp) (featurep 'bytecomp)
             (not (and (fboundp 'advice--p)
                       (cl-some (lambda (name) (advice--p (symbol-function name)))
                                '(macroexpand-1 macroexp-macroexpand
                                  macroexp--expand-all macroexp--all-forms
                                  autoload-do-load)))))
    (let ((watchers (vector t nil (symbol-function 'indirect-variable)))
          (lookup (symbol-function 'symbol-function))
          (getter (symbol-function 'get))
          (bound-fn (symbol-function 'fboundp))
          (original (symbol-function 'macroexp-macroexpand))
          (expand (symbol-function 'macroexp--expand-all))
          (macroexpand-one (symbol-function 'macroexpand-1))
          (autoload-load (symbol-function 'autoload-do-load)))
      (fset 'macroexp-macroexpand
            (byte-compile
             (lambda (form env)
               (if (and (null env)
                        (eq (symbol-function 'macroexpand-1) macroexpand-one)
                        (or (not (consp form))
                            (and (eq (symbol-function 'symbol-function) lookup)
                                 (eq (symbol-function 'fboundp) bound-fn)
                                 (eq (symbol-function 'autoload-do-load) autoload-load)
                                 (let ((head (car form)))
                                   (and (symbolp head)
                                        (let ((definition (symbol-function head)))
                                          ;; Follow aliases and autoloads only
                                          ;; through the full macroexpander.
                                          (or (null definition)
                                              (and (not (symbolp definition))
                                                   (not (memq (car-safe definition)
                                                              '(autoload macro))))))))))
                        (eq (symbol-function 'get) getter)
                        (emacs-eval--macroexp-unwatched-p watchers))
                   form
                 (funcall original form env)))))
      (let ((macroexpand (symbol-function 'macroexp-macroexpand)))
        ;; Use GNU macroexp--accumulate to preserve list sharing and the
        ;; original skip semantics; only the recursive atom call is elided.
        (fset 'macroexp--all-forms
              (byte-compile
               (lambda (forms &optional skip)
                 (macroexp--accumulate (form forms)
                   (if (or (null skip) (zerop skip))
                       (if (and (not (consp form)) (null macroexpand-all-environment)
                                (eq (symbol-function 'get) getter)
                                (emacs-eval--macroexp-unwatched-p watchers)
                                (eq (symbol-function 'macroexp--expand-all) expand)
                                (eq (symbol-function 'macroexp-macroexpand) macroexpand)
                                (eq (symbol-function 'macroexpand-1) macroexpand-one))
                           form
                         (macroexp--expand-all form))
                     (setq skip (1- skip)) form))))))
      (dolist (name '(macroexpand--all-toplevel macroexpand-all))
        (when (interpreted-function-p (symbol-function name))
          (fset name (byte-compile (symbol-function name))))))
    (setq emacs-eval--macroexp-shortcuts-installed t)))

;; Misc Emacs metadata declarations that are no-ops at run-time.
(unless (fboundp 'declare)
  (defmacro declare (&rest _decls)
    "Polyfill: no-op (compile-time hint surface)."
    nil))

(unless (fboundp 'with-no-warnings)
  (defmacro with-no-warnings (&rest body)
    "Polyfill: just eval BODY; no compiler around."
    (cons 'progn body)))

(unless (fboundp 'with-suppressed-warnings)
  (defmacro with-suppressed-warnings (_warnings &rest body)
    "Polyfill: ignore WARNINGS, eval BODY."
    (cons 'progn body)))


(provide 'emacs-eval)

;;; emacs-eval.el ends here

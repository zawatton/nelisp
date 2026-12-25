;;; nelisp-eval.el --- Elisp evaluator in pure Elisp  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; Author: zawatton <kurozawawo@gmail.com>

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Phase 1 Week 5-24 evaluator core.  Enough of Elisp to run `fib',
;; `factorial', `cond'-driven recursion, short-circuiting `and' / `or',
;; `when' / `unless' guards, closures that capture + mutate their
;; lexical environment, tagged non-local exits, error handling via
;; `condition-case', and true dynamic binding for symbols declared
;; with `defvar' or `defconst'.
;;
;; Implemented special forms:
;;   quote, function, if, cond, and, or, when, unless,
;;   progn, prog1, prog2, let, let*, lambda, defun, defvar,
;;   defvar-local, defconst, cl-defun, setq, while, catch, throw,
;;   unwind-protect, condition-case
;;
;; Installed builtins (delegated to the host Elisp functions):
;;   List:   car cdr caar cadr cdar cddr
;;           cons list null not atom consp listp
;;           length nth nthcdr last reverse nreverse append
;;           member memq assq assoc setcar setcdr
;;   Eq:     eq eql equal identity ignore
;;   Arith:  + - * / mod /= < <= > >= =
;;           1+ 1- abs max min zerop numberp integerp
;;   String: stringp concat substring string=
;;           string-to-number number-to-string upcase downcase
;;           format prin1-to-string
;;   Symbol: symbolp keywordp intern make-symbol symbol-name gensym
;;   Hash:   make-hash-table gethash puthash remhash clrhash
;;           hash-table-p hash-table-count
;;   Error:  error signal user-error define-error
;; Plus NeLisp-aware wrappers that must see our closure tag or our
;; hash tables: funcall apply mapcar mapc mapconcat boundp fboundp
;; symbol-value.
;;
;; Core macros (installed via `nelisp--install-core-macros', sources
;; in `nelisp--core-macro-source' — written in NeLisp itself thanks
;; to the Phase 2 backquote reader): defsubst declare-function push
;; pop dolist dotimes.
;;
;; The macro system (defmacro / macroexpand / macroexpand-all) lives
;; in `nelisp-macro.el'; this file only hosts the two hooks that make
;; it work: the `nelisp--macros' registry and the evaluator dispatch
;; arm that routes macro calls through `nelisp-macroexpand'.
;;
;; Deferred (still out of scope for this file):
;;   dolist / dotimes (trivial once macros land via nelisp-macro.el)
;;   princ / prin1 / message side-effect output (tests prefer pure
;;   `prin1-to-string' / `format' variants anyway)
;;   dynamic binding on function parameters (only `let' / `let*'
;;   bindings go dynamic for special names; lambda params stay
;;   lexical regardless, a deliberate Phase 1 simplification)
;;
;; `catch' / `throw' / `unwind-protect' delegate to the host Elisp
;; equivalents.  The semantics are identical, and threading through
;; Elisp's implementation means NeLisp errors that bubble up through
;; any number of host-level cleanup layers unwind correctly.
;;
;; Dynamic binding follows Emacs's special-variable discipline: a
;; symbol becomes dynamic by appearing in `nelisp--specials' (set by
;; `defvar' / `defconst').  `let' / `let*' inspect that flag per
;; binding and, for specials, save the previous global value, install
;; the new one, and restore on every exit path via `unwind-protect'.
;; Variable lookup checks `nelisp--specials' first so dynamic names
;; never shadow-through a lexical environment frame.
;;
;; NeLisp keeps its own function / global tables rather than writing to
;; the host Emacs symbol cells, so running `(nelisp-eval '(defun fib …))'
;; does not pollute the host environment and vice versa.  Primitive
;; function bindings are still borrowed from Emacs — they will be
;; re-implemented natively when Phase 5 rewrites the relevant C code
;; in NeLisp.

;;; Code:

(require 'nelisp-vendor-source)

(require 'nelisp-read)
;; Phase 6.2.0 — anvil-http port preparation. `url-host' / `url-port' /
;; `url-filename' / `url-type' are cl-defstruct accessors defined in
;; `url-parse', and `url-hexify-string' is autoloaded from `url-util'; without
;; an explicit require they remain unbound, so the primitive install loop
;; stores an autoload placeholder or nothing at all.
;;
;; Optional, because these are host libraries and this file is also loaded by
;; the standalone runtime, which has no Emacs underneath it to find them in.
;; A hard require there aborts the load outright -- measured 2026-08-19, once
;; `load' stopped stepping over signals: `eval-elisp-artifact' died on
;; `file-missing: url-parse', and every tree library that reaches this file
;; (nelisp-load, nelisp-macro, nelisp-artifact) died with it.
;;
;; Their absence is already handled, and not by being ignored: the install
;; loop below guards each entry with `fboundp' and skips the ones the host
;; cannot supply, which defers the failure to a real `void-function' signal at
;; the point some artifact actually calls `url-host'.  That is louder and
;; better placed than a load-time abort in a runtime that was never going to
;; have `url-parse'.  See the docstring on `nelisp--install-primitives'.
(require 'url-parse nil t)
(require 'url-util nil t)

(define-error 'nelisp-eval-error
  "NeLisp evaluation error")

(define-error 'nelisp-unbound-variable
  "NeLisp: symbol's value is void"
  'nelisp-eval-error)

(define-error 'nelisp-variable-alias-error
  "NeLisp: invalid or cyclic variable alias"
  'nelisp-eval-error)

(unless (get 'cyclic-variable-indirection 'error-conditions)
  (define-error 'cyclic-variable-indirection
    "Cyclic variable indirection" 'nelisp-eval-error))

(define-error 'nelisp-void-function
  "NeLisp: symbol's function is void"
  'nelisp-eval-error)

;;; Global state -------------------------------------------------------

(defvar nelisp--functions (make-hash-table :test 'eq)
  "Symbol -> primitive function or NeLisp closure.
Populated by `defun' and by `nelisp--install-primitives'.")

(defvar nelisp--globals (make-hash-table :test 'eq)
  "Symbol -> value for top-level definitions (defvar, global setq).")

(defvar nelisp--variable-aliases (make-hash-table :test 'eq)
  "Variable alias symbol -> target symbol, separate from value/function cells.")

(defvar nelisp--specials (make-hash-table :test 'eq)
  "Set of symbols declared special via `defvar'.
Reserved for the Week 17+ lexical/dynamic binding split — currently
populated but not yet consulted during binding.")

(defvar nelisp--macros (make-hash-table :test 'eq)
  "Symbol -> NeLisp closure used as a macro expander.
Populated by `defmacro' (see `nelisp-macro.el').  Keys stay distinct
from `nelisp--functions': a name is either a function or a macro,
never both.")

(declare-function nelisp--host-boundp "ext:host" (symbol))
(declare-function nelisp--host-symbol-value "ext:host" (symbol))
(declare-function nelisp--host-fboundp "ext:host" (symbol))
(declare-function nelisp--host-symbol-function "ext:host" (symbol))
(declare-function nelisp--host-apply "ext:host" (function &rest arguments))
(declare-function nelisp--host-fmakunbound "ext:host" (symbol))
(declare-function nelisp--builtin-require "nelisp-load"
                  (feature &optional filename noerror))
(declare-function nelisp--builtin-provide "nelisp-load"
                  (feature &optional subfeatures))
(declare-function nelisp--eval-defmacro "nelisp-macro" (args env))
(declare-function nelisp-macroexpand "nelisp-macro" (form))
(declare-function nelisp-bc-run "nelisp-bytecode" (bcl &optional args))
(declare-function nelisp-native-function-call "nelisp-artifact" (fn args))

(defconst nelisp--unbound (make-symbol "nelisp-unbound")
  "Sentinel returned from hash-table lookups when a key is missing.")

(defun nelisp-variable-canonical-symbol (sym)
  "Return SYM's terminal variable alias target.
Signal `nelisp-variable-alias-error' for malformed or cyclic metadata."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (let ((target (gethash sym nelisp--variable-aliases nelisp--unbound)))
    (if (eq target nelisp--unbound)
        sym
      (let ((seen (make-hash-table :test 'eq))
            (current sym))
        (while (not (eq target nelisp--unbound))
          (when (gethash current seen)
            (signal 'cyclic-variable-indirection (list sym)))
          (puthash current t seen)
          (unless (symbolp target)
            (signal 'nelisp-variable-alias-error
                    (list 'invalid-target current target)))
          (setq current target
                target (gethash current nelisp--variable-aliases
                                nelisp--unbound)))
        (when (gethash current seen)
          (signal 'cyclic-variable-indirection (list sym)))
        current))))

(defun nelisp-variable-get (sym &rest defaults)
  "Read SYM's global value via its canonical alias target.
Optional DEFAULT (or `nelisp--unbound' when omitted) is returned on a miss."
  (when (> (length defaults) 1)
    (signal 'wrong-number-of-arguments
            (list 'nelisp-variable-get (1+ (length defaults)))))
  (let ((canonical (nelisp-variable-canonical-symbol sym)))
    (if (or (null canonical) (eq canonical t) (keywordp canonical))
        canonical
      (gethash canonical nelisp--globals
               (if defaults (car defaults) nelisp--unbound)))))

(defun nelisp-variable-put (sym value)
  "Set SYM's global value at its canonical alias target; return VALUE."
  (let ((canonical (nelisp-variable-canonical-symbol sym)))
    (when (or (null canonical) (eq canonical t) (keywordp canonical))
      (signal 'setting-constant (list sym)))
    (puthash canonical value nelisp--globals)))

(defun nelisp-variable-install-alias (alias target)
  "Install ALIAS -> TARGET atomically and return TARGET.
An already-bound target wins; otherwise ALIAS's prior effective value is
transferred to TARGET.  Function cells and plists are not changed."
  (unless (symbolp alias)
    (signal 'wrong-type-argument (list 'symbolp alias)))
  (when (or (null alias) (eq alias t) (keywordp alias))
    (signal 'error
            (list (format "Cannot make a constant an alias: %s" alias))))
  (unless (symbolp target)
    (signal 'wrong-type-argument (list 'symbolp target)))
  ;; Validate the prospective edge before changing either table.  This
  ;; preserves an existing alias if retargeting would introduce a cycle.
  (let ((seen (make-hash-table :test 'eq))
        (current target)
        (next (gethash target nelisp--variable-aliases nelisp--unbound)))
    (while (not (eq next nelisp--unbound))
      (when (or (eq current alias) (gethash current seen))
        (signal 'cyclic-variable-indirection (list target)))
      (puthash current t seen)
      (unless (symbolp next)
        (signal 'nelisp-variable-alias-error
                (list 'invalid-target current next)))
      (setq current next
            next (gethash current nelisp--variable-aliases nelisp--unbound)))
    (when (or (eq current alias) (gethash current seen))
      (signal 'cyclic-variable-indirection (list target)))
    (let* ((prior (nelisp-variable-get alias nelisp--unbound))
           (target-value (nelisp-variable-get target nelisp--unbound))
           (target-name (nelisp-variable-canonical-symbol target)))
      (when (and (eq target-value nelisp--unbound)
                 (not (eq prior nelisp--unbound)))
        (puthash target-name prior nelisp--globals))
      (puthash alias target nelisp--variable-aliases)
      (remhash alias nelisp--globals)
      (puthash alias t nelisp--specials)
      (puthash target t nelisp--specials)
      target)))

(defun nelisp-variable-makunbound (sym)
  "Unbind SYM; if it is an alias, detach only that alias."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (when (or (null sym) (eq sym t) (keywordp sym))
    (signal 'setting-constant (list sym)))
  (if (not (eq (gethash sym nelisp--variable-aliases nelisp--unbound)
               nelisp--unbound))
      (progn
        (remhash sym nelisp--variable-aliases)
        (remhash sym nelisp--globals))
    (remhash (nelisp-variable-canonical-symbol sym) nelisp--globals))
  sym)

(defun nelisp-variable-boundp (sym)
  "Return non-nil if SYM or its variable alias target has a value."
  (cond
   ((memq sym '(nil t)) t)
   ((keywordp sym) t)
   (t (not (eq (nelisp-variable-get sym nelisp--unbound)
               nelisp--unbound)))))

;;; Closure representation --------------------------------------------

(defsubst nelisp-eval--closure-p (x)
  "Non-nil when X is this evaluator's (nelisp-closure ENV PARAMS BODY) list.
Named apart from the runtime's `nelisp--closure-p' (heap closures):
defining that name here replaced the runtime predicate, so `closurep'
answered nil for every closure and advice-add failed in
`oclosure--copy' once this file was loaded."
  (and (consp x) (eq (car x) 'nelisp-closure)))

(defsubst nelisp--native-function-p (x)
  (and (consp x) (eq (car x) 'nelisp-native-function)))

(defun nelisp--make-closure (env params body)
  "Build a callable from ENV / PARAMS / BODY.
When `nelisp-bytecode' is loaded and the body compiles cleanly,
the result is a `nelisp-bcl' that runs on the VM.  Otherwise the
interpreter closure form `(nelisp-closure ENV PARAMS BODY)' is
returned and `nelisp--apply-closure' handles it."
  (or (and (fboundp 'nelisp-bc-try-compile-lambda)
           (funcall 'nelisp-bc-try-compile-lambda env params body))
      (list 'nelisp-closure env params body)))

(defun nelisp--make-interpreter-closure (env params body)
  "Build an interpreter-only closure from ENV / PARAMS / BODY."
  (list 'nelisp-closure env params body))

(defun nelisp--lambda-body (body)
  "Return BODY without its optional docstring and declaration forms.
Emacs treats a string after the lambda list in `defun' and `lambda'
as documentation, and leading `declare' forms as definition metadata,
not executable body forms."
  (let ((forms (if (and (consp body) (stringp (car body)))
                   (cdr body)
                 body)))
    (while (and (consp forms)
                (consp (car forms))
                (eq (caar forms) 'declare))
      (setq forms (cdr forms)))
    forms))

(defsubst nelisp--closure-env    (c) (nth 1 c))
(defsubst nelisp--closure-params (c) (nth 2 c))
(defsubst nelisp--closure-body   (c) (nth 3 c))

(defun nelisp--ensure-macro-system ()
  "Load the NeLisp macro implementation when evaluator dispatch needs it."
  (unless (and (fboundp 'nelisp--eval-defmacro)
               (fboundp 'nelisp-macroexpand))
    (require 'nelisp-macro)))

;;; Lookup -------------------------------------------------------------

(defun nelisp--lookup (sym env)
  "Return SYM's value in ENV (alist) then in globals.
Special (dynamic) variables bypass ENV and read directly from
`nelisp--globals' — that is what makes them dynamic.  Signal
`nelisp-unbound-variable' if nothing binds SYM."
  (cond
   ((eq sym nil) nil)
   ((eq sym t) t)
   ((keywordp sym) sym)
   ((gethash sym nelisp--specials)
    (nelisp--global-value sym))
   (t
    (let ((cell (assq sym env)))
      (if cell
          (cdr cell)
        (nelisp--global-value sym))))))

(defun nelisp--global-value (sym)
  "Return SYM's global value: the NeLisp table first, then the host's.
A variable the host binds (e.g. `coding-system-for-write', read by host
library code this evaluator calls into) has no entry in `nelisp--globals';
reading it from the host matches what Emacs itself would answer.  Signal
`nelisp-unbound-variable' when neither binds SYM."
  (let ((g (nelisp-variable-get sym nelisp--unbound)))
    (cond
     ((not (eq g nelisp--unbound)) g)
     ((nelisp--host-boundp sym) (nelisp--host-symbol-value sym))
     (t (signal 'nelisp-unbound-variable (list sym))))))

(defun nelisp--function-of (sym)
  "Return the callable bound to SYM in `nelisp--functions'.
Signal `nelisp-void-function' if none is bound."
  (let ((f (gethash sym nelisp--functions nelisp--unbound)))
    (if (eq f nelisp--unbound)
        (signal 'nelisp-void-function (list sym))
      f)))

;;; Evaluator ----------------------------------------------------------

(defun nelisp-eval-form (form env)
  "Evaluate FORM in lexical ENV (alist of (symbol . value))."
  (cond
   ((or (numberp form) (stringp form) (keywordp form)
        (eq form nil) (eq form t))
    form)
   ((symbolp form)
    (nelisp--lookup form env))
   ((consp form)
    (let ((head (car form))
          (args (cdr form)))
      (cond
       ((eq head 'quote)     (car args))
       ((eq head 'function)  (nelisp--eval-function (car args) env))
       ((eq head 'if)        (nelisp--eval-if args env))
       ((eq head 'cond)      (nelisp--eval-cond args env))
       ((eq head 'and)       (nelisp--eval-and args env))
       ((eq head 'or)        (nelisp--eval-or args env))
       ((eq head 'when)      (nelisp--eval-when args env))
       ((eq head 'unless)    (nelisp--eval-unless args env))
       ((eq head 'progn)     (nelisp--eval-body args env))
       ((eq head 'prog1)     (nelisp--eval-prog1 args env))
       ((eq head 'prog2)     (nelisp--eval-prog2 args env))
       ((eq head 'let)       (nelisp--eval-let args env))
       ((eq head 'let*)      (nelisp--eval-let* args env))
       ((eq head 'lambda)
        (nelisp--make-closure env (car args)
                              (nelisp--lambda-body (cdr args))))
       ((eq head 'defun)     (nelisp--eval-defun args env))
       ((eq head 'defvar)    (nelisp--eval-defvar args env))
       ((eq head 'defvar-local) (nelisp--eval-defvar-local args env))
       ((eq head 'defconst)  (nelisp--eval-defconst args env))
       ((eq head 'cl-defun)  (nelisp--eval-cl-defun args env))
       ((eq head 'setq)      (nelisp--eval-setq args env))
       ((eq head 'while)     (nelisp--eval-while args env))
       ((eq head 'catch)           (nelisp--eval-catch args env))
       ((eq head 'throw)           (nelisp--eval-throw args env))
       ((eq head 'unwind-protect)  (nelisp--eval-unwind-protect args env))
       ((eq head 'condition-case)  (nelisp--eval-condition-case args env))
       ((eq head 'defmacro)
        (nelisp--ensure-macro-system)
        (nelisp--eval-defmacro args env))
       ((and (symbolp head)
             (not (eq (gethash head nelisp--macros nelisp--unbound)
                      nelisp--unbound)))
        (nelisp--ensure-macro-system)
        (nelisp-eval-form (nelisp-macroexpand (cons head args)) env))
       ;; A macro the host defines but this evaluator's tables do not
       ;; (`dolist', `dotimes', ... when `nelisp--install-core-macros' has
       ;; not run, as on the standalone source-command path): expand it
       ;; with the host macro function and evaluate the expansion here.
       ((and (symbolp head)
             (eq (gethash head nelisp--functions nelisp--unbound)
                 nelisp--unbound)
             (nelisp--host-fboundp head)
             (let ((hf (nelisp--host-symbol-function head)))
               (and (consp hf) (eq (car hf) 'macro))))
        (nelisp-eval-form
         (nelisp--host-apply (cdr (nelisp--host-symbol-function head)) args)
         env))
       (t (nelisp--eval-call head args env)))))
   ;; Vectors (and the other non-cons, non-symbol objects) evaluate to
   ;; themselves, as in Emacs Lisp; `make-byte-code' constants rely on it.
   (t form)))

(defun nelisp--eval-body (forms env)
  "Evaluate FORMS sequentially in ENV, return the last value."
  (let ((last nil))
    (while forms
      (setq last (nelisp-eval-form (car forms) env)
            forms (cdr forms)))
    last))

(defun nelisp--eval-if (args env)
  "(if TEST THEN ELSE...) — ELSE is an implicit progn."
  (if (nelisp-eval-form (car args) env)
      (nelisp-eval-form (cadr args) env)
    (nelisp--eval-body (cddr args) env)))

(defun nelisp--eval-cond (args env)
  "(cond (TEST BODY...) ...) — first truthy test wins.
If a clause has no body, the test value itself is returned."
  (catch 'nelisp--cond-done
    (dolist (clause args)
      (unless (consp clause)
        (signal 'nelisp-eval-error
                (list "cond clause must be a list" clause)))
      (let ((test-val (nelisp-eval-form (car clause) env)))
        (when test-val
          (throw 'nelisp--cond-done
                 (if (cdr clause)
                     (nelisp--eval-body (cdr clause) env)
                   test-val)))))
    nil))

(defun nelisp--eval-and (args env)
  "(and FORM...) — short-circuit; `(and)' returns t."
  (if (null args)
      t
    (catch 'nelisp--and-done
      (let ((last nil))
        (while args
          (setq last (nelisp-eval-form (car args) env))
          (unless last
            (throw 'nelisp--and-done nil))
          (setq args (cdr args)))
        last))))

(defun nelisp--eval-or (args env)
  "(or FORM...) — return first truthy value, else nil."
  (catch 'nelisp--or-done
    (dolist (form args)
      (let ((v (nelisp-eval-form form env)))
        (when v
          (throw 'nelisp--or-done v))))
    nil))

(defun nelisp--eval-when (args env)
  "(when TEST BODY...) — body as implicit progn, or nil if TEST false."
  (when (nelisp-eval-form (car args) env)
    (nelisp--eval-body (cdr args) env)))

(defun nelisp--eval-unless (args env)
  "(unless TEST BODY...) — inverse of `when'."
  (unless (nelisp-eval-form (car args) env)
    (nelisp--eval-body (cdr args) env)))

(defun nelisp--eval-prog1 (args env)
  "(prog1 FIRST BODY...) — return FIRST's value after evaluating BODY."
  (let ((first (nelisp-eval-form (car args) env)))
    (nelisp--eval-body (cdr args) env)
    first))

(defun nelisp--eval-prog2 (args env)
  "(prog2 FIRST SECOND BODY...) — return SECOND's value."
  (nelisp-eval-form (car args) env)
  (let ((second (nelisp-eval-form (cadr args) env)))
    (nelisp--eval-body (cddr args) env)
    second))

(defun nelisp--eval-function (form env)
  "(function FORM) — quote a lambda as a NeLisp closure over ENV."
  (cond
   ((and (consp form) (eq (car form) 'lambda))
    (nelisp--make-closure env (cadr form)
                          (nelisp--lambda-body (cddr form))))
   ((symbolp form) form)
   (t (signal 'nelisp-eval-error
              (list "cannot take function value of" form)))))

(defun nelisp--split-binding (b env)
  "Return (SYM . VAL) from a let binding spec B, evaluating in ENV.
B is either a bare symbol or a two-element list (SYM INIT)."
  (cond
   ((symbolp b) (cons b nil))
   ((and (consp b) (symbolp (car b)))
    (cons (car b) (nelisp-eval-form (cadr b) env)))
   (t (signal 'nelisp-eval-error
              (list "malformed let binding" b)))))

(defun nelisp--restore-dynamic (saves)
  "Restore dynamic bindings from SAVES, a list of (SYM NEW OLD).
Entries recorded via `nelisp--unbound' become `remhash' restores."
  (dolist (d saves)
    (let ((sym (car d))
          (old (nth 2 d)))
      (if (eq old nelisp--unbound)
          (remhash sym nelisp--globals)
        (puthash sym old nelisp--globals)))))

(defun nelisp--eval-let (args env)
  "(let ((VAR VAL) ...) BODY...) — parallel binding.
Lexical names extend ENV.  Names in `nelisp--specials' save their
previous global value, set the new value globally, and are restored
on every exit path from BODY (normal, throw, or error)."
  (let ((bindings (car args))
        (body (cdr args))
        (lex-pairs nil)
        (dyn-saves nil))
    (dolist (b bindings)
      (let* ((p (nelisp--split-binding b env))
             (sym (car p))
             (val (cdr p)))
        (if (gethash sym nelisp--specials)
            (let ((global-sym (nelisp-variable-canonical-symbol sym)))
              (push (list global-sym val
                        (gethash global-sym nelisp--globals nelisp--unbound))
                    dyn-saves))
          (push (cons sym val) lex-pairs))))
    (dolist (d dyn-saves)
      (nelisp-variable-put (car d) (nth 1 d)))
    (unwind-protect
        (nelisp--eval-body body (append (nreverse lex-pairs) env))
      (nelisp--restore-dynamic dyn-saves))))

(defun nelisp--eval-let* (args env)
  "(let* ((VAR VAL) ...) BODY...) — sequential binding.
Each successive init form sees the prior bindings — lexical ones
via the extended ENV, dynamic ones via the global table that `let'
has just mutated."
  (let ((bindings (car args))
        (body (cdr args))
        (new-env env)
        (dyn-saves nil))
    (unwind-protect
        (progn
          (dolist (b bindings)
            (let* ((p (nelisp--split-binding b new-env))
                   (sym (car p))
                   (val (cdr p)))
              (if (gethash sym nelisp--specials)
                  (let ((global-sym (nelisp-variable-canonical-symbol sym)))
                    (push (list global-sym val
                                (gethash global-sym nelisp--globals
                                         nelisp--unbound))
                          dyn-saves)
                    (nelisp-variable-put global-sym val))
                (setq new-env (cons (cons sym val) new-env)))))
          (nelisp--eval-body body new-env))
      (nelisp--restore-dynamic dyn-saves))))

(defun nelisp--eval-defun (args env)
  "(defun NAME (PARAMS) BODY...) — install a global closure."
  (let ((name (car args))
        (params (cadr args))
        (body (nelisp--lambda-body (cddr args))))
    (unless (symbolp name)
      (signal 'nelisp-eval-error (list "defun needs a symbol" name)))
    (puthash name (nelisp--make-closure env params body)
             nelisp--functions)
    name))

(defun nelisp--eval-cl-defun (args env)
  "(cl-defun NAME (PARAMS) BODY...) — install a closure with CL optionals.
The host evaluator only supports the `org-macs.el' subset here:
required args, `&optional' entries as symbols or `(VAR DEFAULT
[SUPPLIEDP])', and `&rest'."
  (let ((name (car args))
        (params (cadr args))
        (body (nelisp--lambda-body (cddr args))))
    (unless (symbolp name)
      (signal 'nelisp-eval-error (list "cl-defun needs a symbol" name)))
    (puthash name (nelisp--make-interpreter-closure env params body)
             nelisp--functions)
    name))

(defun nelisp--eval-defvar (args env)
  "(defvar NAME [INITVAL [DOCSTRING]]) — declare special, maybe init."
  (let ((name (car args)))
    (unless (symbolp name)
      (signal 'nelisp-eval-error (list "defvar needs a symbol" name)))
    ;; A binding already live in ENV keeps shadowing: Emacs only makes the
    ;; variable special for bindings made after the `defvar', while the
    ;; initial value still goes to the toplevel (global) cell.
    (unless (assq name env)
      (puthash name t nelisp--specials))
    (when (and (cdr args)
               (eq (nelisp-variable-get name nelisp--unbound)
                   nelisp--unbound))
      (nelisp-variable-put name (nelisp-eval-form (cadr args) env)))
    name))

(defun nelisp--eval-defvar-local (args env)
  "(defvar-local NAME VALUE [DOCSTRING]) — like `defvar' at load time.
The host-side NeLisp evaluator does not model buffer-local lookup, so
artifact replay needs only the top-level declaration and default value
installation that `defvar-local' performs before adding its localness
metadata."
  (nelisp--eval-defvar args env))

(defun nelisp--eval-defconst (args env)
  "(defconst NAME VALUE [DOCSTRING]) — always (re-)initializes unlike `defvar'."
  (let ((name (car args)))
    (unless (symbolp name)
      (signal 'nelisp-eval-error (list "defconst needs a symbol" name)))
    (unless (cdr args)
      (signal 'nelisp-eval-error (list "defconst needs a value" name)))
    (puthash name t nelisp--specials)
    (nelisp-variable-put name (nelisp-eval-form (cadr args) env))
    name))

(defun nelisp--eval-setq (args env)
  "(setq SYM VAL [SYM VAL ...]) — update lexical if bound, else global."
  (let ((last nil))
    (while args
      (unless (cdr args)
        (signal 'nelisp-eval-error (list "setq with odd args")))
      (let* ((sym (car args))
             (val (nelisp-eval-form (cadr args) env))
             (cell (assq sym env)))
        (unless (symbolp sym)
          (signal 'nelisp-eval-error (list "setq non-symbol" sym)))
        (if (and cell (not (gethash sym nelisp--specials)))
            (setcdr cell val)
          (nelisp-variable-put sym val))
        (setq last val)
        (setq args (cddr args))))
    last))

(defun nelisp--eval-while (args env)
  "(while TEST BODY...) — returns nil."
  (while (nelisp-eval-form (car args) env)
    (nelisp--eval-body (cdr args) env))
  nil)

(defun nelisp--eval-catch (args env)
  "(catch TAG-FORM BODY...) — tagged non-local exit sink."
  (let ((tag (nelisp-eval-form (car args) env)))
    (catch tag
      (nelisp--eval-body (cdr args) env))))

(defun nelisp--eval-throw (args env)
  "(throw TAG-FORM VALUE-FORM) — transfer control to matching catch."
  (let ((tag (nelisp-eval-form (car args) env))
        (val (nelisp-eval-form (cadr args) env)))
    (throw tag val)))

(defun nelisp--eval-unwind-protect (args env)
  "(unwind-protect BODYFORM UNWINDFORMS...) — cleanup runs on every exit.
Normal completion, NeLisp `throw', and any signaled error all unwind
through the cleanup block."
  (unwind-protect
      (nelisp-eval-form (car args) env)
    (nelisp--eval-body (cdr args) env)))

(defun nelisp--handler-matches-p (spec conditions)
  "Return non-nil if SPEC matches one of CONDITIONS.
SPEC is the car of a `condition-case' handler — a condition symbol,
a list of condition symbols, or `t' to catch anything.  CONDITIONS
is the error's `error-conditions' chain (most specific first)."
  (cond
   ((eq spec t) t)
   ((symbolp spec) (memq spec conditions))
   ((listp spec)
    (catch 'nelisp--handler-match
      (dolist (s spec)
        (when (memq s conditions)
          (throw 'nelisp--handler-match t)))
      nil))
   (t nil)))

(defun nelisp--eval-condition-case (args env)
  "(condition-case VAR BODYFORM (CONDITION HANDLER-BODY...)...).
VAR is bound to the signaled error data inside a matching handler
(or left unbound when VAR is nil).  Handlers are tried in order;
the first match wins.  Unmatched errors propagate to the caller."
  (let ((var (car args))
        (bodyform (cadr args))
        (handlers (cddr args)))
    (unless (or (null var) (symbolp var))
      (signal 'nelisp-eval-error
              (list "condition-case VAR must be symbol or nil" var)))
    (condition-case err
        (nelisp-eval-form bodyform env)
      (t
       (let* ((conditions (get (car err) 'error-conditions))
              (matched nil))
         (catch 'nelisp--cc-done
           (dolist (h handlers)
             (unless (consp h)
               (signal 'nelisp-eval-error
                       (list "condition-case handler must be a list" h)))
             (when (nelisp--handler-matches-p (car h) conditions)
               (setq matched h)
               (throw 'nelisp--cc-done nil))))
         (if matched
             (let ((handler-env (if var
                                    (cons (cons var err) env)
                                  env)))
               (nelisp--eval-body (cdr matched) handler-env))
           (signal (car err) (cdr err))))))))

(defun nelisp--eval-call (head args env)
  "Evaluate a function call (HEAD ARGS...) in ENV."
  (let ((fn (cond
             ((symbolp head) (nelisp--function-of head))
             ((and (consp head) (eq (car head) 'lambda))
              (nelisp--make-closure env (cadr head) (cddr head)))
             ((nelisp-eval--closure-p head) head)
             (t (signal 'nelisp-eval-error
                        (list "not callable" head))))))
    (nelisp--apply fn
                   (mapcar (lambda (a) (nelisp-eval-form a env)) args))))

;;; Apply --------------------------------------------------------------

;; Host-layer `apply'.  When this file is evaluated by NeLisp itself,
;; the symbol `apply' resolves to the self-hosted `nelisp--builtin-apply',
;; which calls the self-hosted `nelisp--apply', whose primitive branch
;; calls `apply' again -- an endless cycle for any host subr (e.g. the
;; captured `provide').  `nelisp--host-apply' is bridged from the host
;; into `nelisp--functions' by `nelisp--install-primitives' and is never
;; redefined by source evaluation (the `fboundp' guard sees the bridge),
;; so a primitive reached from self-hosted code is invoked by the host.
;; On the plain host it is simply GNU `apply'.
(unless (fboundp 'nelisp--host-apply)
  (defalias 'nelisp--host-apply (symbol-function 'apply)))

;; Host-layer `fboundp', bridged the same way.  The NeLisp `fboundp'
;; only sees `nelisp--functions', which is empty in a self-hosted copy of
;; this file, so the guard in `nelisp--install-primitives' would skip
;; every primitive there.
(unless (fboundp 'nelisp--host-boundp)
  (defalias 'nelisp--host-boundp (symbol-function 'boundp)))
(unless (fboundp 'nelisp--host-symbol-value)
  (defalias 'nelisp--host-symbol-value (symbol-function 'symbol-value)))
(unless (fboundp 'nelisp--host-symbol-function)
  (defalias 'nelisp--host-symbol-function (symbol-function 'symbol-function)))
(unless (fboundp 'nelisp--host-fset)
  (defalias 'nelisp--host-fset (symbol-function 'fset)))
(unless (fboundp 'nelisp--host-fmakunbound)
  (defalias 'nelisp--host-fmakunbound (symbol-function 'fmakunbound)))
(unless (fboundp 'nelisp--host-fboundp)
  (defalias 'nelisp--host-fboundp (symbol-function 'fboundp)))

(defun nelisp--apply (fn args)
  "Apply FN to the already-evaluated ARGS list.
A symbol FN looks in `nelisp--functions' first so NeLisp-only defuns
passed to higher-order primitives (e.g. `mapcar') dispatch correctly;
it falls through to the host Elisp binding only when the symbol is
not registered in our table, which keeps host helper symbols like
`nelisp--builtin-mapcar' callable when they appear inline.

A `nelisp-bcl' (bytecode closure built by `nelisp-bytecode.el')
dispatches straight into the VM."
  (cond
   ((nelisp--native-function-p fn)
    (if (fboundp 'nelisp-native-function-call)
        (nelisp-native-function-call fn args)
      (nelisp--apply (nth 3 fn) args)))
   ;; Inline the bcl check rather than introducing a defsubst — the
   ;; self-host probe evaluates this very file at NeLisp level, and a
   ;; named helper would add one host stack frame per NeLisp-on-NeLisp
   ;; `nelisp--apply' call, which is enough to trip
   ;; `max-lisp-eval-depth' inside `nelisp--install-core-macros'.
   ((and (consp fn) (eq (car fn) 'nelisp-bcl))
    (if (fboundp 'nelisp-bc-run)
        ;; Direct call rather than `funcall 'nelisp-bc-run' — byte-compile
        ;; can resolve this to a constant jump, saving a symbol-indirection
        ;; per CALL on the hot recursive path (fib 21k invocations).
        (nelisp-bc-run fn args)
      (signal 'nelisp-eval-error
              (list "bcl received without bytecode VM loaded" fn))))
   ((nelisp-eval--closure-p fn)
    (nelisp--apply-closure fn args))
   ((symbolp fn)
    (let ((nfn (gethash fn nelisp--functions nelisp--unbound)))
      (if (eq nfn nelisp--unbound)
          (if (functionp fn)
              (nelisp--host-apply fn args)
            (signal 'nelisp-void-function (list fn)))
        (nelisp--apply nfn args))))
   ((functionp fn)
    (nelisp--host-apply fn args))
   (t
    (signal 'nelisp-eval-error (list "not a function" fn)))))

(defun nelisp--apply-closure (fn args)
  (let* ((params (nelisp--closure-params fn))
         (body   (nelisp--closure-body fn))
         (cenv   (nelisp--closure-env fn))
         (call-env (nelisp--bind-params params args cenv)))
    (nelisp--eval-body body call-env)))

(defun nelisp--bind-params (params args env)
  "Extend ENV by binding PARAMS to ARGS.
Supports plain Elisp `&optional' / `&rest' lambda lists plus the
`cl-defun' subset needed by `org-macs.el': optional entries written
as `(VAR DEFAULT [SUPPLIEDP])'."
  (let ((state 'required)
        (done nil))
    (while (and params (not done))
      (let ((p (car params)))
        (cond
         ((eq p '&optional)
          (setq state 'optional)
          (setq params (cdr params)))
         ((eq p '&rest)
          (setq params (cdr params))
          (unless (and params (symbolp (car params)))
            (signal 'nelisp-eval-error (list "&rest without symbol")))
          (setq env (cons (cons (car params) args) env))
          (setq args nil)
          (setq params nil)
          (setq done t))
         (t
          (cond
           ((eq state 'required)
            (unless (symbolp p)
              (signal 'nelisp-eval-error
                      (list "unsupported required parameter" p)))
            (when (null args)
              (signal 'nelisp-eval-error (list "too few args")))
            (setq env (cons (cons p (car args)) env))
            (setq args (cdr args))
            (setq params (cdr params)))
           ((symbolp p)
            (setq env (cons (cons p (car args)) env))
            (setq args (cdr args))
            (setq params (cdr params)))
           ((and (consp p)
                 (symbolp (car p))
                 (<= (safe-length p) 3))
            (let* ((var (car p))
                   (default-form (cadr p))
                   (suppliedp (nth 2 p))
                   (supplied (not (null args)))
                   (val (if supplied
                            (prog1 (car args)
                              (setq args (cdr args)))
                          (nelisp-eval-form default-form env))))
              (when (and suppliedp (not (symbolp suppliedp)))
                (signal 'nelisp-eval-error
                        (list "optional supplied-p must be symbol" suppliedp)))
              (setq env (cons (cons var val) env))
              (when suppliedp
                (setq env (cons (cons suppliedp supplied) env)))
              (setq params (cdr params))))
           (t
            (signal 'nelisp-eval-error
                    (list "unsupported optional parameter" p))))))))
    (when args
      (signal 'nelisp-eval-error (list "too many args")))
    env))

;;; Primitive install --------------------------------------------------

(defconst nelisp--primitive-symbols
  '(;; Pair / list constructors + shape predicates
    car cdr car-safe caar cadr cdar cddr caddr cdddr
    cons list null not atom consp listp nlistp
    length nth nthcdr reverse nreverse append
    safe-length take
    member memq assq assoc
    ;; List mutation (cons cell slot writes)
    setcar setcdr
    ;; General sequence / list helpers (Phase 5-B.0)
    copy-sequence elt nconc delq
    ;; Equality / identity / type predicates
    eq eql equal identity ignore functionp subrp vectorp recordp
    documentation-stringp
    ;; Vector constructors
    vector make-vector
    ;; Arithmetic
    + - * / mod /= < <= > >= =
    1+ 1- abs max min zerop numberp integerp float
    ;; Bit arithmetic
    ash logand logior
    ;; String / format
    stringp concat substring substring-no-properties string= string-equal string-lessp string-to-number number-to-string
    upcase downcase format prin1-to-string string make-string
    aref aset nelisp--raw-aref nelisp--raw-aset
    nelisp--char-table-vector-bridge-p
    string-match-p string-match match-beginning match-end compare-strings
    char-or-string-p
    ;; String search / split (Phase 5-B.0)
    string-search split-string
    ;; Symbol surface (interning side; variable / function cells handled
    ;; via NeLisp-aware wrappers below for our own table — but the
    ;; host `symbol-function' is a useful escape hatch for bootstrap)
    symbolp keywordp intern make-symbol symbol-name bare-symbol gensym
    symbol-function fset
    ;; Property lists (used by condition-case to read error-conditions)
    get put plist-get plist-put
    ;; Hash tables — raw data, safe to delegate wholesale
    make-hash-table gethash puthash remhash clrhash
    hash-table-p hash-table-count
    ;; Feature registry — `featurep' lets NeLisp `require' trust the
    ;; host when NeLisp source is evaluated inside an Emacs session
    ;; that has already loaded the same feature (self-host + cycle)
    featurep
    ;; I/O (side-effect, but used for NeLisp-internal diagnostics).  The
    ;; standalone prelude supplies an early `load-file' bridge before the
    ;; generated bundle reaches `emacs-load.el'; hosted `nelisp-load.el'
    ;; replaces these entries with its NeLisp-owned loaders when loaded.
    message load load-file
    ;; Terminal & frame metrics (Phase 5-B.0 — redisplay/eventloop 下地)
    send-string-to-terminal frame-width frame-height
    ;; Timer scheduling (Phase 5-B.0 — eventloop fallback と diagnostics)
    run-at-time
    ;; Subprocess primitives (Phase 5-C.0)
    make-process process-send-string process-send-eof
    process-live-p process-status process-exit-status
    kill-process delete-process accept-process-output
    process-id process-name process-command process-buffer
    set-process-sentinel set-process-filter
    ;; This process's OWN id, as distinct from a child's `process-id'.
    ;; On the list because the self-hosted evaluator has to look it up
    ;; itself: `emacs-pid' became a real answer rather than a 0 stub, and
    ;; source-fallback -- the one substrate that evaluates probed forms
    ;; through `nelisp-eval' rather than the native evaluator -- would
    ;; otherwise report void-function where every other substrate answers.
    emacs-pid
    ;; Network primitives (Phase 5-C.0)
    make-network-process
    ;; File system primitives (Phase 5-C.0)
    file-attributes file-exists-p file-directory-p
    delete-file rename-file
    ;; Host-buffer helpers used by HTTP parsing / file-notify (Phase 5-C.0)
    goto-char point point-min point-max
    buffer-substring-no-properties re-search-forward
    ;; List util (Phase 5-C.0)
    assq-delete-all delete
    ;; Time + numeric rounding + RNG (Phase 5-D.0 — worker metrics
    ;; and correlation id generation)
    float-time format-time-string truncate random
    ;; Stdio I/O (Phase 5-E.0 — MCP server line-delimited JSON-RPC)
    princ terpri read-from-minibuffer
    ;; File I/O + path parsing (Phase 5-E.0 — file-read / file-outline
    ;; tool handlers)
    insert-file-contents buffer-string file-name-extension
    ;; Host-buffer construction for process captures (Phase 5-E.0 —
    ;; git-log / git-status tool handlers)
    generate-new-buffer kill-buffer
    ;; Regex capture + line metadata (Phase 5-E.0 — file-outline
    ;; tool dispatcher)
    line-number-at-pos match-string
    ;; SQLite primitives (Phase 5-F.1.0 — anvil-state port 前提、
    ;; host 委譲 SBCL-style。with-sqlite-transaction は移植性不安定
    ;; のため primitive 化せず、手書き BEGIN/COMMIT で回避)
    sqlite-available-p sqlitep sqlite-open sqlite-close
    sqlite-execute sqlite-select
    ;; URL + crypto primitives (Phase 6.2.0 — anvil-http port 前提、
    ;; SBCL-style host 委譲。url package は Emacs 29 built-in、
    ;; url-host / url-port / url-filename / url-type は url-parse の
    ;; cl-defstruct accessors なので require 'url-parse 済 (上記)。
    ;; 動的バインド変数 url-request-method / url-request-extra-headers
    ;; は host symbol cell に住むため NeLisp 側の dynamic-let では
    ;; 触れない — 高水準 wrapper (nelisp-http-fetch 等、Phase 6.2.1)
    ;; が host で let-bind してから url-retrieve-synchronously を呼ぶ
    ;; 設計とする)
    url-retrieve-synchronously url-generic-parse-url
    url-encode-url url-hexify-string url-unhex-string
    url-recreate-url
    url-host url-port url-filename url-type
    secure-hash
    ;; Error plumbing — `error' / `signal' / `user-error' / `define-error'
    ;; all hook into the host condition system that `condition-case'
    ;; already knows how to catch.
    error signal user-error define-error
    ;; substrate-parity presence sweep (2026-08-22): these ten names are
    ;; the source-fallback KNOWN GAP entries in
    ;; `tools/substrate-parity-accepted.el' -- `nelisp--install-
    ;; primitives' only ever considers a name that is IN this list, so a
    ;; name genuinely `fboundp' in the ambient substrate (a native
    ;; primitive, or one of the wrapper `defun's
    ;; `scripts/nelisp-standalone-build.el' installs before loading this
    ;; file -- e.g. `match-data', alongside `string-match'/`string-
    ;; match-p' just above it) was never copied into `nelisp-eval's own
    ;; function table simply for being absent HERE, not for being
    ;; missing.  Measured per name against a rebuilt binary before this
    ;; comment was written (see the commit that added this block for the
    ;; per-name GATE-COUNT evidence): all ten are `fboundp' in every
    ;; substrate this table's own `(when (fboundp sym) ...)' guard runs
    ;; under, `nelisp--write-stdout-bytes' included, even though it is a
    ;; NeLisp-internal name rather than a borrowed host primitive like
    ;; the rest of this list -- it needs the exact same copy-into-
    ;; `nelisp--functions' treatment for `nelisp-eval's own `fboundp'
    ;; check (used by this file's `probe-emit' shim, and by user code
    ;; doing the same thing) to see it.
    prin1 intern-soft read-from-string match-data read make-temp-name
    floor % unibyte-string nelisp--write-stdout-bytes
    ;; `string-bytes': unmasked by the fix above, not part of the
    ;; original ten -- form 7 of the behavioral corpus
    ;; (`(string-bytes (unibyte-string 233))') crashed on
    ;; `void-function:unibyte-string' before that fix, which hid this
    ;; second, independent gap behind it (the corpus form's SECOND call
    ;; never ran).  Measured the same way: `fboundp' in every substrate
    ;; this table's guard runs under.
    string-bytes
    ;; `defvaralias': the twelfth name tried against form 35's
    ;; `void-function:defvaralias' -- MEASURED NOT TO FIX IT, unlike the
    ;; eleven above.  Kept anyway: `defvaralias' is a genuine plain
    ;; function in host Elisp (ordinary evaluated arguments, a real
    ;; `symbol-function', despite reading like special-form syntax at a
    ;; call site), so it belongs in a "host primitives borrowed
    ;; wholesale" list on principle, and it DOES fix the same crash in
    ;; the sibling source-CACHE substrate (marker file present) --
    ;; verified directly with `eval-elisp-source' against a rebuilt
    ;; binary, marker present vs. removed, both measured before this
    ;; comment was written.  source-fallback specifically (marker
    ;; removed, the pure re-interpreted-from-.el path) still answers
    ;; void-function even with this name present in the list, meaning
    ;; `(fboundp 'defvaralias)' is false in THAT bootstrap's ambient
    ;; environment before `nelisp--install-primitives' ever runs its
    ;; `(when (fboundp sym) ...)' guard -- unlike every other name in
    ;; this block, which is fboundp in both.  Root cause not isolated
    ;; further here; see `tools/substrate-parity-accepted.el's note on
    ;; this key for the KNOWN GAP writeup.
    defvaralias
    ;; Pure data primitives the substrate-parity corpus reaches from
    ;; source-fallback (forms 39/40, 56-58, 64-66, 73).  Each is a plain
    ;; function with no NeLisp-table state, so borrowing it is exact.
    logxor string-as-unibyte make-char-table char-table-p make-byte-code
    autoload multibyte-string-p string-to-multibyte make-record sort
    set-char-table-parent char-table-parent char-table-extra-slot
    set-char-table-extra-slot char-table-range set-char-table-range
    garbage-collect char-table-subtype)
  "Host Elisp primitives borrowed wholesale by Phase 1 NeLisp.
Each entry is copied by `symbol-function' at install time so the
host's bytecode / subr implementation runs unchanged.")

(defun nelisp--builtin-funcall (fn &rest args)
  "NeLisp-aware `funcall': accepts NeLisp closures and primitives."
  (nelisp--apply fn args))

(defun nelisp--builtin-apply (fn &rest args)
  "NeLisp-aware `apply': splices the last argument like Elisp `apply'."
  (let ((flat (cond
               ((null args) nil)
               (t (append (butlast args) (car (last args)))))))
    (nelisp--apply fn flat)))

(defun nelisp--builtin-mapcar (fn seq)
  "NeLisp-aware `mapcar': FN may be a NeLisp closure, a symbol
resolved through `nelisp--functions', or a host Elisp primitive."
  (let ((result nil))
    (while seq
      (push (nelisp--apply fn (list (car seq))) result)
      (setq seq (cdr seq)))
    (nreverse result)))

(defun nelisp--builtin-mapc (fn seq)
  "NeLisp-aware `mapc': side-effect only, returns SEQ."
  (let ((orig seq))
    (while seq
      (nelisp--apply fn (list (car seq)))
      (setq seq (cdr seq)))
    orig))

(defun nelisp--builtin-mapconcat (fn seq separator)
  "NeLisp-aware `mapconcat'."
  (let ((out "")
        (first t)
        (sep (or separator "")))
    (while seq
      (unless first
        (setq out (concat out sep)))
      (setq out (concat out (nelisp--apply fn (list (car seq)))))
      (setq first nil)
      (setq seq (cdr seq)))
    out))

(defun nelisp--builtin-maphash (fn table)
  "NeLisp-aware `maphash': FN receives (KEY VALUE) for each entry.
FN may be a NeLisp closure, a symbol routed through
`nelisp--functions', or a host Elisp primitive.  Returns nil like
the host `maphash'."
  (maphash (lambda (k v) (nelisp--apply fn (list k v))) table)
  nil)

(defun nelisp--builtin-boundp (sym)
  "Non-nil if SYM has a value in the NeLisp global table.
Self-evaluating atoms (nil, t, keywords) are always bound."
  (or (nelisp-variable-boundp sym)
      (nelisp--host-boundp sym)))

(defun nelisp--builtin-fboundp (sym)
  "Non-nil if SYM has a function (or macro) in the NeLisp tables."
  (or (not (eq (gethash sym nelisp--functions nelisp--unbound)
               nelisp--unbound))
      (not (eq (gethash sym nelisp--macros nelisp--unbound)
               nelisp--unbound))))

(defun nelisp--builtin-symbol-value (sym)
  "Return SYM's NeLisp value — dynamic / global only, not lexical.
Matches Elisp `symbol-value' which never sees lexical bindings."
  (nelisp--global-value sym))

(defun nelisp--builtin-set (sym value)
  "NeLisp-aware `set': store VALUE in the NeLisp global table for SYM.
The host `set' would write the host value cell, which `symbol-value'
and `boundp' in this evaluator never read."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (nelisp-variable-put sym value)
  value)

(defun nelisp--builtin-makunbound (sym)
  "NeLisp-aware `makunbound': unbind SYM in the NeLisp global table."
  (nelisp-variable-makunbound sym))

(defun nelisp--builtin-fmakunbound (sym)
  "NeLisp-aware `fmakunbound': drop SYM's function and macro bindings.
The host cell is cleared too, except for a borrowed host primitive,
whose host cell must stay intact for the rest of the process."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (remhash sym nelisp--functions)
  (remhash sym nelisp--macros)
  (unless (memq sym nelisp--primitive-symbols)
    (nelisp--host-fmakunbound sym))
  sym)

(defun nelisp--builtin-symbol-function (sym)
  "NeLisp-aware `symbol-function': the NeLisp table first, then the host.
`defun' in this evaluator stores into `nelisp--functions', which the
host `symbol-function' never sees."
  (let ((f (gethash sym nelisp--functions nelisp--unbound)))
    (if (eq f nelisp--unbound)
        (let ((m (gethash sym nelisp--macros nelisp--unbound)))
          (if (eq m nelisp--unbound)
              (and (nelisp--host-fboundp sym) (nelisp--host-symbol-function sym))
            (cons 'macro m)))
      f)))

(defun nelisp--builtin-fset (sym definition)
  "NeLisp-aware `fset': set SYM's function in the NeLisp table only.
The host's function cell is left alone, so interpreted code cannot redefine
the runtime's own functions."
  (unless (symbolp sym)
    (signal 'wrong-type-argument (list 'symbolp sym)))
  (if definition
      (puthash sym definition nelisp--functions)
    (remhash sym nelisp--functions))
  (remhash sym nelisp--macros)
  definition)

(defun nelisp--builtin-defvaralias (new-alias base-variable &optional _doc)
  "NeLisp-aware `defvaralias': alias in the NeLisp variable tables."
  (nelisp-variable-install-alias new-alias base-variable))

(defun nelisp--builtin-eval (form &optional _lexical)
  "NeLisp-aware `eval': evaluate FORM in the NeLisp evaluator."
  (nelisp-eval-form form nil))

(defun nelisp--builtin-defalias (symbol definition &optional _docstring)
  "Set SYMBOL's function cell in the NeLisp runtime to DEFINITION.
Like Emacs `defalias', return SYMBOL after installing the new
binding.  DEFINITION may be a symbol alias or any callable object
accepted by `nelisp--apply'."
  (unless (symbolp symbol)
    (signal 'wrong-type-argument (list 'symbolp symbol)))
  (puthash symbol definition nelisp--functions)
  symbol)

(defun nelisp-eval-function-store-ready-p ()
  "Return non-nil when the NeLisp function-cell store is available."
  (and (boundp 'nelisp--functions)
       (hash-table-p nelisp--functions)))

(defun nelisp-eval-function-cell-ref (symbol absent)
  "Return SYMBOL's function cell, or ABSENT when the cell is not present.
ABSENT is supplied by the caller so a stored nil remains distinguishable."
  (unless (symbolp symbol)
    (signal 'wrong-type-argument (list 'symbolp symbol)))
  (unless (nelisp-eval-function-store-ready-p)
    (signal 'nelisp-eval-error (list :function-store-unavailable)))
  (gethash symbol nelisp--functions absent))

(defun nelisp-eval-function-cell-present-p (symbol)
  "Return non-nil when SYMBOL has a function-cell entry."
  (let ((absent (make-symbol "nelisp-eval-function-absent")))
    (not (eq (nelisp-eval-function-cell-ref symbol absent) absent))))

(defun nelisp-eval-function-cell-put (symbol value)
  "Set SYMBOL's function cell to VALUE and return VALUE."
  (unless (symbolp symbol)
    (signal 'wrong-type-argument (list 'symbolp symbol)))
  (unless (nelisp-eval-function-store-ready-p)
    (signal 'nelisp-eval-error (list :function-store-unavailable)))
  (puthash symbol value nelisp--functions)
  value)

(defun nelisp-eval-function-cell-delete (symbol)
  "Remove SYMBOL's function-cell entry.

Return nil, matching `remhash', whether or not SYMBOL had an entry."
  (unless (symbolp symbol)
    (signal 'wrong-type-argument (list 'symbolp symbol)))
  (unless (nelisp-eval-function-store-ready-p)
    (signal 'nelisp-eval-error (list :function-store-unavailable)))
  (remhash symbol nelisp--functions))

(defun nelisp-eval-function-cell-snapshot (symbols)
  "Return copied (SYMBOL PRESENT VALUE) records for SYMBOLS."
  (unless (and (proper-list-p symbols) (cl-every #'symbolp symbols))
    (signal 'wrong-type-argument (list 'list-of-symbols-p symbols)))
  (let ((absent (make-symbol "nelisp-eval-function-absent")))
    (mapcar (lambda (symbol)
              (let ((value (nelisp-eval-function-cell-ref symbol absent)))
                (if (eq value absent)
                    (list symbol nil nil)
                  (list symbol t value))))
            symbols)))

(defun nelisp-eval-function-cell-snapshot-all ()
  "Return a copied alist of present function-cell names and values."
  (unless (nelisp-eval-function-store-ready-p)
    (signal 'nelisp-eval-error (list :function-store-unavailable)))
  (let (entries)
    (maphash (lambda (symbol value) (push (cons symbol value) entries))
             nelisp--functions)
    entries))

(defun nelisp-eval-function-cell-restore (snapshot)
  "Restore function-cell presence and values from SNAPSHOT records."
  (unless (and (proper-list-p snapshot)
               (cl-every (lambda (record)
                           (and (proper-list-p record)
                                (= (length record) 3)
                                (symbolp (nth 0 record))
                                (memq (nth 1 record) '(nil t))))
                         snapshot))
    (signal 'wrong-type-argument (list 'function-cell-snapshot-p snapshot)))
  (unless (nelisp-eval-function-store-ready-p)
    (signal 'nelisp-eval-error (list :function-store-unavailable)))
  (dolist (record snapshot)
    (if (nth 1 record)
        (puthash (nth 0 record) (nth 2 record) nelisp--functions)
      (remhash (nth 0 record) nelisp--functions)))
  t)

(defun nelisp-eval-function-defalias (symbol definition &optional docstring)
  "Install DEFINITION in SYMBOL's NeLisp function cell and return SYMBOL."
  (nelisp--builtin-defalias symbol definition docstring))

;; `nelisp-load.el' owns the real one -- circular detection, NOERROR,
;; a provide check.  This is the Phase 2 placeholder from before that
;; existed, and it is unconditional, so the winner is decided by load
;; order: today nelisp-load.el loads second and the real one wins, but
;; anything that pulls nelisp-eval in afterwards silently gets a
;; `require' that loads nothing and returns the feature.  Yield instead.
(unless (fboundp 'nelisp--builtin-require)
  (defun nelisp--builtin-require (feature &optional _filename _noerror)
  "Phase 2 NeLisp `require' stub.
NeLisp does not yet maintain a module table; the dependents are
expected to have been loaded by the host before NeLisp evaluates
the source.  Return FEATURE unchanged so callers see the same
shape as Elisp's own `require'."
  feature))

;; Same story as `nelisp--builtin-require' above: nelisp-load.el owns
;; the registry-backed one, this is the placeholder from before it.
(unless (fboundp 'nelisp--builtin-provide)
  (defun nelisp--builtin-provide (feature &optional _subfeatures)
    "Phase 2 NeLisp `provide' stub.
No module registry yet; just acknowledge the symbol so source files
that end with `(provide ...)' work as-is."
    feature))

(defun nelisp--install-primitives ()
  "Bind every primitive symbol in `nelisp--functions'.
Host Emacs functions cover pure data ops; higher-order primitives
and tables-specific queries go through NeLisp-aware wrappers so
closures, NeLisp-only defuns, and our own hash tables stay visible.

`nelisp--primitive-symbols' assumes a real-Emacs host, where every
entry (including sqlite-/url-/process-/terminal-facing ones) is
always `fboundp'.  On the standalone NeLisp runtime's own bootstrap
substrates (`eval-elisp-artifact' et al., which self-host this very
evaluator before the host has anything beyond the stdlib prelude
installed) that assumption does not hold for every entry.  Before
this `fboundp' guard, a single missing entry (e.g. `string-match-p'
prior to Doc 143's regexp matcher being loaded, or a rarely-used
entry such as `char-or-string-p') made `symbol-function' signal
`void-function' and abort this whole call -- silently skipping every
remaining `puthash', including `funcall'/`apply'/`mapcar' below.
Skipping an unbound entry here defers that same `void-function' to
the point some artifact actually calls it (now a real, catchable
signal per FINDINGS.md recommendation 1(a)), instead of taking down
primitive installation for entries nothing in a given run needs."
  ;; Bridge every host-layer alias defined above.  A self-hosted copy of
  ;; this file evaluates their `fboundp' guards against `nelisp--functions';
  ;; an alias missing there is redefined from the table-aware
  ;; `symbol-function', so `nelisp--host-fset' became `nelisp--builtin-fset'
  ;; itself and recursed (tramp cycle 2: excessive-lisp-nesting).
  (dolist (alias '(nelisp--host-apply nelisp--host-fboundp nelisp--host-boundp
                   nelisp--host-symbol-value nelisp--host-symbol-function
                   nelisp--host-fset nelisp--host-fmakunbound))
    (puthash alias (symbol-function alias) nelisp--functions))
  (dolist (sym nelisp--primitive-symbols)
    (when (nelisp--host-fboundp sym)
      (puthash sym (symbol-function sym) nelisp--functions)))
  (puthash 'funcall      #'nelisp--builtin-funcall      nelisp--functions)
  (puthash 'apply        #'nelisp--builtin-apply        nelisp--functions)
  (puthash 'mapcar       #'nelisp--builtin-mapcar       nelisp--functions)
  (puthash 'mapc         #'nelisp--builtin-mapc         nelisp--functions)
  (puthash 'mapconcat    #'nelisp--builtin-mapconcat    nelisp--functions)
  (puthash 'maphash      #'nelisp--builtin-maphash      nelisp--functions)
  (puthash 'boundp       #'nelisp--builtin-boundp       nelisp--functions)
  (puthash 'fboundp      #'nelisp--builtin-fboundp      nelisp--functions)
  (puthash 'symbol-value #'nelisp--builtin-symbol-value nelisp--functions)
  (puthash 'nelisp-variable-canonical-symbol
           (symbol-function 'nelisp-variable-canonical-symbol)
           nelisp--functions)
  (puthash 'nelisp-variable-get (symbol-function 'nelisp-variable-get)
           nelisp--functions)
  (puthash 'nelisp-variable-put (symbol-function 'nelisp-variable-put)
           nelisp--functions)
  (puthash 'nelisp-variable-install-alias
           (symbol-function 'nelisp-variable-install-alias)
           nelisp--functions)
  (puthash 'nelisp-variable-makunbound
           (symbol-function 'nelisp-variable-makunbound)
           nelisp--functions)
  (puthash 'nelisp-variable-boundp
           (symbol-function 'nelisp-variable-boundp)
           nelisp--functions)
  (puthash 'set          #'nelisp--builtin-set          nelisp--functions)
  (puthash 'makunbound   #'nelisp--builtin-makunbound   nelisp--functions)
  (puthash 'fmakunbound  #'nelisp--builtin-fmakunbound  nelisp--functions)
  (puthash 'eval         #'nelisp--builtin-eval         nelisp--functions)
  (puthash 'symbol-function #'nelisp--builtin-symbol-function nelisp--functions)
  (puthash 'fset         #'nelisp--builtin-fset         nelisp--functions)
  (puthash 'defvaralias  #'nelisp--builtin-defvaralias  nelisp--functions)
  (puthash 'defalias     #'nelisp--builtin-defalias     nelisp--functions)
  (puthash 'require      #'nelisp--builtin-require      nelisp--functions)
  (puthash 'provide      #'nelisp--builtin-provide      nelisp--functions)
  (when (fboundp 'nelisp--builtin-load-file)
    (puthash 'load-file   #'nelisp--builtin-load-file   nelisp--functions))
  (when (fboundp 'nelisp--builtin-load)
    (puthash 'load        #'nelisp--builtin-load        nelisp--functions))
  ;; Doc 12 §3.4: re-register the NeLisp macroexpand family if
  ;; `nelisp-macro.el' is loaded.  fboundp guard keeps this safe during
  ;; the bootstrap of `nelisp-eval.el' itself.
  (when (fboundp 'nelisp-macro--install-primitives)
    (nelisp-macro--install-primitives))
  ;; Bytecode VM dispatch — registered conditionally so the
  ;; NeLisp-installed `nelisp--apply' can route bcls to the host VM
  ;; via NeLisp `fboundp' / `funcall' even after `nelisp--reset'.
  ;; Only present once nelisp-bytecode.el has been loaded.
  (when (fboundp 'nelisp-bc-run)
    (puthash 'nelisp-bc-run (symbol-function 'nelisp-bc-run)
             nelisp--functions)))

(defun nelisp--install-vendor-association-functions ()
  "Install exact pinned GNU association helpers in the NeLisp evaluator.
The standalone runtime binds a native `alist-get' arm (a subr); installing
GNU's Lisp definition over it would shadow that arm, so it is skipped there.
On a host Emacs `alist-get' is Lisp (byte- or native-compiled), the test below
is nil, and the evaluator keeps installing its pinned GNU copy."
  (let ((forms
         (nelisp-read-all
          (nelisp-vendor-source-forms
           "vendor/staged-emacs-lisp/subr.el"
           (if (let ((f (and (fboundp 'alist-get) (symbol-function 'alist-get))))
                 (and (subrp f)
                      (not (and (fboundp 'subr-native-elisp-p)
                                (subr-native-elisp-p f)))))
               '(assoc-default assoc-delete-all assq-delete-all)
             '(alist-get assoc-default assoc-delete-all assq-delete-all))))))
    (while forms
      (nelisp-eval-form (car forms) nil)
      (setq forms (cdr forms)))))

(defun nelisp--install-vendor-string-functions ()
  "Install exact GNU Emacs 31.1 string helpers in the source evaluator."
  (let ((forms
         (nelisp-read-all
          (concat
           (nelisp-vendor-source-forms
            "vendor/staged-emacs-lisp/subr.el"
            '(string-trim-left string-trim-right string-trim
              string-prefix-p string-suffix-p
              string-equal-ignore-case string-greaterp))
           "\n"
           (nelisp-vendor-source-forms
            "vendor/staged-emacs-lisp/subr.el" '(string= string< string>))
           "\n"
           (nelisp-vendor-source-forms
            "vendor/staged-emacs-lisp/subr.el"
            '(match-string-no-properties))
           "\n"
           (nelisp-vendor-source-form
            "vendor/staged-emacs-lisp/simple.el" 'string-empty-p)))))
    (while forms
      (nelisp-eval-form (car forms) nil)
      (setq forms (cdr forms)))))

(defun nelisp--install-vendor-pure-predicates ()
  "Install exact GNU Emacs 31.1 simple predicates and identity functions."
  ;; These are C-provided globals in GNU Emacs, so the source evaluator's
  ;; separate value table must import the host values after each reset.
  (puthash 'most-positive-fixnum most-positive-fixnum nelisp--globals)
  (puthash 'most-negative-fixnum most-negative-fixnum nelisp--globals)
  (let ((forms
         (nelisp-read-all
          (nelisp-vendor-source-forms
           "vendor/staged-emacs-lisp/subr.el"
           '(gensym-counter gensym frame-configuration-p apply-partially
             booleanp fixnump bignump zerop plusp minusp ignore always)))))
    (while forms
      (nelisp-eval-form (car forms) nil)
      (setq forms (cdr forms)))))

(defun nelisp--install-vendor-list-accessors ()
  "Install exact GNU Emacs 31.1 list-accessor forms in the source evaluator."
  (let ((forms
         (nelisp-read-all
          (nelisp-vendor-source-forms
           "vendor/staged-emacs-lisp/subr.el"
           '(internal--compiler-macro-cXXr caar cadr cdar cddr
             caaar caadr cadar caddr cdaar cdadr cddar cdddr cadddr)))))
    (while forms
      (nelisp-eval-form (car forms) nil)
      (setq forms (cdr forms)))))

(defun nelisp--install-vendor-list-functions ()
  "Install exact GNU Emacs 31.1 list, sequence, and tree helpers."
  (let ((forms
         (nelisp-read-all
          (nelisp-vendor-source-forms
           "vendor/staged-emacs-lisp/subr.el"
           '(last butlast nbutlast copy-tree delete-dups
             number-sequence ensure-list flatten-tree)))))
    (while forms
      (nelisp-eval-form (car forms) nil)
      (setq forms (cdr forms)))))

(defun nelisp--install-vendor-conditional-macros ()
  "Install exact GNU conditional-binding macros after the macro system loads."
  (dolist (group '(("vendor/staged-emacs-lisp/subr.el"
                    internal--build-binding internal--build-bindings)
                   ("vendor/staged-emacs-lisp/macroexp.el" macroexp-progn)
                   ("vendor/staged-emacs-lisp/subr.el"
                    if-let if-let* when-let when-let* and-let* while-let)))
    (let ((forms (nelisp-read-all
                  (nelisp-vendor-source-forms (car group) (cdr group)))))
      (while forms
        (nelisp-eval-form (car forms) nil)
        (setq forms (cdr forms))))))

(defun nelisp--install-vendor-error-helpers ()
  "Install exact GNU Emacs 31.1 error helpers from pinned `subr.el'."
  (let ((forms
         (nelisp-read-all
          (nelisp-vendor-source-forms
           "vendor/staged-emacs-lisp/subr.el" '(ignore-errors ignore-error user-error)))))
    (while forms
      (nelisp-eval-form (car forms) nil)
      (setq forms (cdr forms)))))

(defun nelisp--install-vendor-file-attribute-accessors ()
  "Install exact GNU Emacs 31.1 file attribute accessors from pinned `files.el'."
  (let ((forms
         (nelisp-read-all
          (nelisp-vendor-source-forms
           "vendor/staged-emacs-lisp/files.el"
           '(file-attribute-size file-attribute-modification-time
             file-attribute-file-identifier)))))
    (while forms
      (nelisp-eval-form (car forms) nil)
      (setq forms (cdr forms)))))

(defconst nelisp--core-macro-source
  "\
(defmacro defsubst (name params &rest body)
  (cons (quote defun) (cons name (cons params body))))

(defmacro declare-function (&rest _ignored)
  nil)

(defmacro defgroup (&rest _ignored)
  nil)

(defmacro defcustom (name default &rest _ignored)
  `(defvar ,name ,default))

(defmacro defface (&rest _ignored)
  nil)

(defmacro interactive (&rest _ignored)
  nil)

(defmacro push (elt place)
  `(setq ,place (cons ,elt ,place)))

(defmacro pop (place)
  `(prog1 (car ,place) (setq ,place (cdr ,place))))

(defmacro dolist (spec &rest body)
  (let ((var (car spec))
        (seq-form (cadr spec))
        (result (nth 2 spec))
        (seq-sym (gensym \"dolist-seq-\")))
    `(let ((,seq-sym ,seq-form))
       (while ,seq-sym
         (let ((,var (car ,seq-sym)))
           ,@body)
         (setq ,seq-sym (cdr ,seq-sym)))
       ,result)))

(defmacro dotimes (spec &rest body)
  (let ((var (car spec))
        (count-form (cadr spec))
        (result (nth 2 spec))
        (limit-sym (gensym \"dotimes-n-\")))
    `(let ((,limit-sym ,count-form)
           (,var 0))
       (while (< ,var ,limit-sym)
         ,@body
         (setq ,var (+ ,var 1)))
       ,result)))
"
  "Core macros installed on top of the NeLisp primitive substrate.
Written as a string so the NeLisp reader parses the embedded
backquote / unquote / splice directly — we get to use the reader
features landed in Phase 2 Week 3-6 to bootstrap the macros that
Phase 1 deferred.  `nelisp--install-core-macros' evaluates every
top-level form here in order against the NeLisp global tables.")

(defun nelisp--install-core-macros ()
  "Parse `nelisp--core-macro-source' and evaluate every top-level form.
Must run after `nelisp--install-primitives' since some macro bodies
call `gensym' to avoid lexical capture.  The body uses a plain
`while' loop rather than `dolist' so the install bootstrap stays
self-sufficient — `dolist' is one of the macros being installed."
  (let ((forms (nelisp-read-all nelisp--core-macro-source)))
    (while forms
      (nelisp-eval (car forms))
      (setq forms (cdr forms))))
  ;; GNU helpers are installed only after the evaluator bootstraps `defsubst'.
  (nelisp--install-vendor-string-functions)
  (nelisp--install-vendor-error-helpers)
  (nelisp--install-vendor-file-attribute-accessors))

;;; Public API ---------------------------------------------------------

;;;###autoload
(defun nelisp-eval (form)
  "Evaluate FORM (as returned by `nelisp-read') and return its value."
  (nelisp-eval-form form nil))

;;;###autoload
(defun nelisp-eval-string (str)
  "Read STR as one sexp and evaluate it."
  (nelisp-eval (nelisp-read str)))

(defun nelisp--reset ()
  "Clear all global NeLisp state and reinstall primitives + core macros.
Intended for test hygiene; callers should expect to re-run every
`defun' / `defvar' from scratch afterwards."
  (clrhash nelisp--functions)
  (clrhash nelisp--globals)
  (clrhash nelisp--variable-aliases)
  (clrhash nelisp--specials)
  (clrhash nelisp--macros)
  (nelisp--install-primitives)
  (nelisp--install-vendor-pure-predicates)
  (nelisp--install-vendor-association-functions)
  (nelisp--install-vendor-list-accessors)
  (nelisp--install-vendor-list-functions)
  (nelisp--install-core-macros)
  (when (featurep 'nelisp-macro)
    (nelisp--install-vendor-conditional-macros))
  (when (fboundp 'nelisp-load--reset-registry)
    (nelisp-load--reset-registry)))

(nelisp--install-primitives)
(nelisp--install-vendor-pure-predicates)
(nelisp--install-vendor-association-functions)
(nelisp--install-vendor-list-accessors)
(nelisp--install-vendor-list-functions)
;; Core macros (dolist / push / defsubst / …) reach into the evaluator
;; via the macro system, which lives in `nelisp-macro.el'.  That file
;; has not been loaded yet when this file is read, so
;; `nelisp--install-core-macros' is called from `src/nelisp.el' once
;; every module is in place — see the `(nelisp--install-core-macros)'
;; call there.  `nelisp--reset' already covers test hygiene because
;; tests only run after `nelisp.el' has completed loading.

(provide 'nelisp-eval)

;;; nelisp-eval.el ends here

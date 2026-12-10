;;; par-syntax-entry-macro-indent.el --- Standard macro indentation -*- lexical-binding: t; -*-
;; The list is the GNU 31.1 -Q macros with indentation metadata after
;; loading the core features below.  Keep the list stable so missing
;; metadata cannot make a name disappear from the comparison.

(dolist (feature '(cl-lib cl-macs cl-generic gv pcase rx seq map subr-x
                    macroexp easy-mmode eieio-core ert let-alist))
  (require feature))

(dolist (name '(and-let* atomic-change-group backtrace--with-output-variables
                cl--define-built-in-type cl-block cl-callf cl-callf2 cl-case
                cl-defgeneric cl-define-compiler-macro cl-defmacro cl-defmethod
                cl-defstruct cl-defsubst cl-deftype cl-defun
                cl-destructuring-bind cl-do cl-do* cl-do-all-symbols
                cl-do-symbols cl-dolist cl-dotimes cl-ecase cl-etypecase
                cl-eval-when cl-flet cl-flet* cl-generic-define-context-rewriter
                cl-generic-define-generalizer cl-iter-defun cl-labels cl-letf
                cl-letf* cl-macrolet cl-multiple-value-bind
                cl-multiple-value-setq cl-once-only cl-progv cl-return-from
                cl-symbol-macrolet cl-the cl-typecase cl-with-accessors
                cl-with-gensyms combine-after-change-calls combine-change-calls
                comment-with-narrowing condition-case-unless-debug
                debugger-env-macro def-edebug-spec defcustom defface defgroup
                define-advice define-alternatives define-globalized-minor-mode
                define-minor-mode define-obsolete-function-alias
                define-obsolete-variable-alias define-widget-keywords defmacro
                defsubst deftheme defun defvar-keymap defvar-local
                delay-mode-hooks dlet dolist dolist-with-progress-reporter
                dont-compile dotimes dotimes-with-progress-reporter
                easy-menu-define easy-mmode-define-navigation easy-mmode-defmap
                easy-mmode-defsyntax eldoc--documentation-strategy-defcustom
                ert-deftest ert-info ert-with-buffer-renamed
                ert-with-buffer-selected ert-with-test-buffer eval-and-compile
                eval-when-compile gv-define-expander gv-define-setter gv-letplace
                handler-bind if-let if-let* ignore-error ignore-errors
                inhibit-auto-revert isearch-define-mode-toggle lambda let-alist
                let-when-compile letrec macroexp--accumulate
                macroexp--with-extended-form-stack macroexp-let2 macroexp-let2*
                macroexp-preserve-posification map-let minibuffer-with-setup-hook
                named-let oclosure--lambda oclosure-define oclosure-lambda pcase
                pcase-defmacro pcase-dolist pcase-exhaustive pcase-lambda
                pcase-let pcase-let* prog2 replace--push-stack rx-define rx-let
                rx-let-eval save-mark-and-excursion save-match-data
                save-selected-window save-window-excursion seq-doseq seq-let
                static-if static-unless static-when thread-first thread-last
                track-mouse unless when when-let when-let* while-let
                while-no-input with-auto-compression-mode
                with-buffer-unmodified-if-unchanged with-case-table
                with-category-table with-coding-priority with-current-buffer
                with-current-buffer-window with-delayed-message
                with-demoted-errors with-displayed-buffer-window
                with-environment-variables with-eval-after-load
                with-existing-directory with-file-modes with-help-window
                with-local-quit with-locale-environment with-memoization
                with-minibuffer-completions-window
                with-minibuffer-selected-window with-mutex with-output-to-string
                with-output-to-temp-buffer with-restriction with-selected-frame
                with-selected-window with-silent-modifications
                with-suppressed-warnings with-syntax-table with-temp-buffer
                with-temp-buffer-window with-temp-file with-temp-message
                with-timeout with-undo-amalgamate with-window-non-dedicated
                with-work-buffer with-wrapper-hook without-remote-files
                without-restriction))
  (prin1 (list name (get name 'lisp-indent-function)))
  (terpri))

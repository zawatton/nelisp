;;; emacs-parity-core-vars.el --- core var fills -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; b1k19: the marker-leak fix made declared-but-unbound core vars signal
;; void-variable (instead of leaking the sentinel as a value).  Fill the safe
;; core ones with real stock values, guarded with `unless boundp'.
;;
;; DEFERRED (empty shim would shadow the package's real map): `isearch-mode-map',
;; `grep-mode-map', `minibuffer-local-completion-map', `mode-line-major-mode-keymap',
;; `vc-hg-log-view-mode-map', `vc-git-log-view-mode-map', `org-org-menu',
;; `evil-command-window-mode-map', `diff-hl-stage-diff-mode-map',
;; `compilation-minor-mode-map', `treemacs-header-projects-button',
;; `sh-mode-syntax-table' -- read while unbound but defined by their package.

;;; Code:

;; --- version (kills the ~141 `emacs-version' cascade) ---
(unless (boundp 'emacs-version) (defvar emacs-version "30.1"))
(unless (boundp 'emacs-major-version) (defvar emacs-major-version 30))
(unless (boundp 'emacs-minor-version) (defvar emacs-minor-version 1))
(unless (boundp 'emacs-build-time) (defvar emacs-build-time nil))
(unless (boundp 'emacs-build-system) (defvar emacs-build-system "nemacs"))
;; GNU consumers (including treesit, loaded by Org) inspect this string for
;; configure switches.  The standalone runtime is built without GNU's
;; configure script, so it has no such switches; do not copy the host build's
;; optional-capability flags into this runtime.
(unless (boundp 'system-configuration-features)
  (defvar system-configuration-features ""
    "String listing some of the main features this Emacs was compiled with.
GNU sets this from configure (emacs.c); the NeLisp standalone has no
configure-time feature list, so it is empty, as for a minimal build."))
(unless (boundp 'system-configuration-options)
  (defvar system-configuration-options ""
    "GNU configure options used to build this runtime; none for standalone."))
;; Native compiler settings visible before the compiler library is loaded.
(defconst nelisp--eln-abi-revision "nelisp-eln-limple-3")
(defconst nelisp--eln-abi-target "x86_64-linux")
(defconst nelisp--eln-abi-configuration
  "ELF64-LE;SysV;GNU-word-tags-v12-leaf;NeLisp-root-frame-v2")
(defconst nelisp--eln-abi-imports
  '((0 . "nl_root_pin_slot_v2(env,ticket,index)")
    (1 . "nl_native_funcall_v2(env,ticket,callee,args,nargs,result)")
    (2 . "nl_native_poll_v2(env,ticket,state,args,nargs,result)")
    (9 . "nl_ct_active_push(env,tag_slot,node)")
    (10 . "nl_ct_active_pop(env,node)")
    (11 . "bf_eq2(a,b)")
    (1030 . "comp--register-subr(7 . 7)")))
(defvar nelisp--eln-abi-hash nil)
(defvar nelisp--eln-abi-inputs nil)
;; Initializers keep dump-wide lexical declarations out of unrelated closures.
(defvar comp-abi-hash nil)
(defvar comp-native-version-dir nil)

(defun nelisp--eln-version-directory (abi layout imports version configuration
                                          options primitives)
  "Hash the producer ABI, preserving the order of IMPORTS and PRIMITIVES."
  (let ((hash (md5 (concat abi "\0" layout "\0" version "\0"
                           configuration "\0" options "\0"
                           (mapconcat #'identity imports "\0") "\0\0"
                           (mapconcat #'identity primitives "\0")))))
    (concat version "-" (substring hash 0 8))))

(defun nelisp--initialize-eln-abi ()
  "Snapshot the runtime ABI before any user Lisp can advise its primitives."
  (unless nelisp--eln-abi-hash
    (require 'nelisp-native-value-abi)
    (let (primitives)
      (mapatoms
       (lambda (symbol)
         (let ((function (symbol-function symbol)))
           (when (and (subr-primitive-p function)
                      (equal (symbol-name symbol) (subr-name function)))
             (let ((arity (subr-arity function)))
               (push (format "%s(%s . %s)" (symbol-name symbol)
                             (car arity) (cdr arity))
                     primitives))))))
      (setq nelisp--eln-abi-inputs
            (list nelisp--eln-abi-revision (number-to-string nelisp-value-layout-version)
                  (mapcar (lambda (entry) (format "%d:%s" (car entry) (cdr entry)))
                          nelisp--eln-abi-imports)
                  emacs-version system-configuration
                  (concat system-configuration-options ";" nelisp--eln-abi-configuration)
                  (sort primitives #'string<))
            comp-native-version-dir (apply #'nelisp--eln-version-directory
                                           nelisp--eln-abi-inputs)
            nelisp--eln-abi-hash (substring comp-native-version-dir -8)
            comp-abi-hash nelisp--eln-abi-hash))))

;; GNU is dumped by loadup.el and keeps its definitions; these are the
;; ones the file binds, copied from it.
(defvar load--bin-dest-dir nil
  "Store the original value passed by \"--bin-dest\" during dump.
Internal use only.")
(defvar load--eln-dest-dir nil
  "Store the original value passed by \"--eln-dest\" during dump.
Internal use only.")

(defun load--fixup-all-elns ()
  "Fix all compilation unit filename.
This to have it working when installed or if Emacs source
directory got moved.  This is set to be a pair in the form of:
\(rel-filename-from-install-bin . rel-filename-from-local-bin)."
  (when (and load--bin-dest-dir load--eln-dest-dir)
      (setq eln-dest-dir
          (concat load--eln-dest-dir "native-lisp/" comp-native-version-dir "/"))
      (maphash (lambda (_ cu)
               (when (stringp (native-comp-unit-file cu))
                 (let* ((file (native-comp-unit-file cu))
                        (preloaded (equal (substring (file-name-directory file)
                                                     -10 -1)
                                          "preloaded"))
                        (eln-dest-dir-eff (if preloaded
                                              (expand-file-name "preloaded"
                                                                eln-dest-dir)
                                            eln-dest-dir)))
                   (native-comp-unit-set-file
                    cu
	            (cons
                     ;; Relative filename from the installed binary.
                     (file-relative-name (expand-file-name
                                          (file-name-nondirectory
                                           file)
                                          eln-dest-dir-eff)
                                         load--bin-dest-dir)
                     ;; Relative filename from the built uninstalled binary.
                     (file-relative-name file invocation-directory))))))
	     comp-loaded-comp-units-h)))

(defvar native-comp-eln-load-path nil)
(defvar nelisp--default-eln-load-path nil)
(defvar native-comp-enable-subr-trampolines t
  "Enable trampolines for advised primitives.
A string specifies a directory for trampoline artifacts.")

;; The aliases GNU's preloaded subr.el makes, so that loading it again
;; finds them and does not warn.
(defvaralias 'comp-enable-subr-trampolines 'native-comp-enable-subr-trampolines)
(defvaralias 'messages-buffer-max-lines 'message-log-max)

(when (fboundp 'nelisp--native-subr-create)
  (autoload 'comp-trampoline-search "nelisp-comp-trampoline")
  (autoload 'nelisp-comp--install-subr-trampoline "nelisp-comp-trampoline")

  (defun nelisp-comp--before-advice-normalize (symbol definition)
    (when (and (bound-and-true-p after-init-time)
               native-comp-enable-subr-trampolines
               (subr-primitive-p definition)
               (eq definition (symbol-function symbol)))
      (nelisp-comp--install-subr-trampoline symbol)))

  (advice-add 'advice--normalize :before #'nelisp-comp--before-advice-normalize)
  (with-eval-after-load 'comp-run
    (defalias 'comp-subr-trampoline-install
      #'nelisp-comp--install-subr-trampoline)))

(defun nelisp--initialize-native-cache-path ()
  "Initialize native compiler settings for this process."
  (unless (eq (indirect-variable 'native-comp-deferred-compilation)
              'native-comp-jit-compilation)
    (defvaralias 'native-comp-deferred-compilation 'native-comp-jit-compilation))
  (when (or (not (boundp 'native-comp-eln-load-path))
            (eq native-comp-eln-load-path nelisp--default-eln-load-path))
    (setq nelisp--default-eln-load-path
          (list (expand-file-name "nelisp-eln-cache/"
                                  (or (bound-and-true-p user-emacs-directory) "~/.emacs.d/"))
                (let ((tree (expand-file-name "../vendor/" invocation-directory)))
                  (if (file-directory-p tree)
                      (expand-file-name "native-lisp/" tree)
                    (expand-file-name "../native-lisp/" invocation-directory))))
          native-comp-eln-load-path nelisp--default-eln-load-path)))

;; treesit.c supplies the registry before Lisp mode autoloads populate it.
;; The library bootstrap has no mode registrations yet.  GNU treesit.el's
;; Custom type reads this registry whenever the real parser is available.
(unless (boundp 'treesit-major-mode-remap-alist)
  (defvar treesit-major-mode-remap-alist nil
    "Alist of ordinary modes and tree-sitter alternatives registered by modes."))

;; --- batch/display context ---
(unless (boundp 'window-system) (defvar window-system nil))
;; window.c DEFVAR (default `window-size', window.c:9519); read by GNU
;; subr.el `internal-temp-output-buffer-show'.
(unless (boundp 'window-combination-limit)
  (defvar window-combination-limit 'window-size
    "If non-nil, splitting a window makes a new parent window."))
;; buffer.c DEFVAR_PER_BUFFER (buffer.c:5756): one value per buffer, nil
;; by default.
(unless (boundp 'mark-active)
  (defvar mark-active nil
    "Non-nil means the mark and region are currently active in this buffer."))
(make-variable-buffer-local 'mark-active)
;; keyboard.c DEFVAR (keyboard.c:14134, initial value (keymap)); GNU
;; bindings.el binds into it.
(unless (boundp 'special-event-map)
  (defvar special-event-map (list 'keymap)
    "Keymap defining bindings for special events to execute at low level."))
;; lread.c DEFVAR (initial value `read'); GNU's M-x completion path
;; (read--expression, load) binds it.
(unless (boundp 'load-read-function)
  (defvar load-read-function 'read
    "Function used for reading expressions."))
;; xdisp.c DEFVAR (global, initial value nil); GNU simple.el and
;; find-file read it.
(unless (boundp 'show-trailing-whitespace)
  (defvar show-trailing-whitespace nil
    "Non-nil means highlight trailing whitespace."))
;; buffer.c DEFVAR_PER_BUFFERs used by GNU files.el's visiting and
;; saving code: one value per buffer, nil by default.
(unless (boundp 'buffer-file-format)
  (defvar buffer-file-format nil
    "List of formats to use when saving this buffer."))
(dolist (var '(buffer-backed-up buffer-file-format buffer-auto-save-file-name
               buffer-file-coding-system))
  (make-variable-buffer-local var))
;; coding.c DEFVAR (coding.c:12000, C default nil); GNU jka-compr.el
;; reads and binds it when writing a compressed file.
(unless (boundp 'last-coding-system-used)
  (defvar last-coding-system-used nil
    "Coding system used in the latest file or process I/O."))
;; fileio.c DEFVAR (fileio.c:6856, C default nil); GNU mule.el (here
;; emacs-mule-gnu.el) sets it to `set-auto-coding'.
(unless (boundp 'set-auto-coding-function)
  (defvar set-auto-coding-function nil
    "If non-nil, a function to call to decide a coding system of file.
Two arguments are passed to this function: the file name
and the length of a file contents following the point.
This function should return a coding system to decode the file contents.
It should check the file name against `auto-coding-alist'.
If no coding system is decided, it should check a coding system
specified in the heading lines with the format:
	-*- ... coding: CODING-SYSTEM; ... -*-
or local variable spec of the tailing lines with `coding:' tag."))
;; callproc.c DEFVAR (default "hexl", callproc.c:2188); GNU ielm.el starts
;; its dummy process with it.
(unless (boundp 'hexl-program-name)
  (defvar hexl-program-name "hexl"
    "File name for the program that converts files to and from hexl format."))
;; xdisp.c DEFVAR_INT (default 0, xdisp.c:38556); GNU info.el binds it
;; around node display.
(unless (boundp 'scroll-conservatively)
  (defvar scroll-conservatively 0
    "Scroll up to this many lines, to bring point back on screen.
If point moves off-screen, redisplay will scroll by up to
`scroll-conservatively' lines in order to bring point just barely
onto the screen again.  If that cannot be done, then redisplay
recenters point as usual.

If the value is greater than 100, redisplay will never recenter point,
but will always scroll just enough text to bring point into view, even
if you move far away.

A value of zero means always recenter point if it moves off screen."))
;; callproc.c DEFVAR (callproc.c:2127; PATH_INFO, epaths.in default
;; "/usr/local/share/info"); GNU info.el builds the Info directory list
;; from it.
(unless (boundp 'configure-info-directory)
  (defvar configure-info-directory "/usr/local/share/info"
    "For internal use by the build procedure only.
This is the name of the directory in which the build procedure installed
Emacs's info files; the default value for `Info-default-directory-list'
includes this."))
;; emacs.c DEFVAR (emacs.c:3565); nil in an installed Emacs.  GNU info.el
;; reads it while building the Info directory list.
(unless (boundp 'installation-directory)
  (defvar installation-directory nil
    "A directory within which to look for the `lib-src' and `etc' directories.
In an installed Emacs, this is normally nil.  It is non-nil if
both `lib-src' (on MS-DOS, `info') and `etc' directories are found
within the variable `invocation-directory' or its parent.  For example,
this is the case when running an uninstalled Emacs executable from its
build directory."))
;; callproc.c DEFVARs (non-Android defaults, callproc.c:2167 and 2173); GNU
;; speedbar.el's `speedbar-fetch-etags-command' defcustom reads the latter.
(unless (boundp 'ctags-program-name)
  (defvar ctags-program-name "ctags"
    "Name of the `ctags' program.
Use this instead of calling `ctags' directly, as `ctags' may have been
renamed to comply with executable naming restrictions on the system."))
(unless (boundp 'etags-program-name)
  (defvar etags-program-name "etags"
    "Name of the `etags' program distributed with Emacs.
Use this instead of calling `etags' directly, as `etags' may have been
renamed to comply with executable naming restrictions on the system."))
;; doc.c DEFVARs: the DOC file's name within `doc-directory', and the object
;; files GNU 31.1's build put into its DOC (help-fns' `help-C-file-name'
;; keeps a DOC source entry only when its file is listed).  The list is the
;; installed GNU Emacs 31.1 value.
(unless (boundp 'internal-doc-file-name)
  (defvar internal-doc-file-name "DOC"
    "Name of file containing documentation strings of built-in symbols."))
(unless (boundp 'build-files)
  (defvar build-files
    '(
    "dispnew.o" "frame.o" "scroll.o" "xdisp.o" "menu.o" "window.o"
    "charset.o" "coding.o" "category.o" "ccl.o" "character.o"
    "chartab.o" "bidi.o" "cm.o" "term.o" "terminal.o" "xfaces.o"
    "gtkutil.o" "emacsgtkfixed.o" "dbusbind.o" "emacs.o" "keyboard.o"
    "macros.o" "keymap.o" "sysdep.o" "bignum.o" "buffer.o" "filelock.o"
    "insdel.o" "marker.o" "minibuf.o" "fileio.o" "dired.o" "cmds.o"
    "casetab.o" "casefiddle.o" "indent.o" "search.o" "regex-emacs.o"
    "undo.o" "alloc.o" "pdumper.o" "data.o" "doc.o" "editfns.o"
    "callint.o" "eval.o" "floatfns.o" "fns.o" "sort.o" "font.o"
    "print.o" "lread.o" "emacs-module.o" "syntax.o" "bytecode.o"
    "comp.o" "dynlib.o" "process.o" "gnutls.o" "callproc.o"
    "region-cache.o" "sound.o" "timefns.o" "atimer.o" "doprnt.o"
    "intervals.o" "textprop.o" "composite.o" "xml.o" "lcms.o"
    "inotify.o" "profiler.o" "decompress.o" "thread.o" "systhread.o"
    "sqlite.o" "treesit.o" "itree.o" "json.o" "ftfont.o" "ftcrfont.o"
    "hbfont.o" "fontset.o" "fringe.o" "image.o" "xgselect.o" "pgtkfns.o"
    "pgtkterm.o" "pgtkselect.o" "pgtkmenu.o" "pgtkim.o" "xsettings.o"
    "terminfo.o")
    "A list of files used to build this Emacs binary."))
;; callproc.c DEFVAR_INT: sysconf (_SC_ARG_MAX) / 4 on POSIX (callproc.c:2249);
;; Linux's ARG_MAX is 2097152.  Read by GNU subr.el
;; `multiple-command-partition-arguments'.
(unless (boundp 'command-line-max-length)
  (defvar command-line-max-length 524288
    "Maximum length of a command and its arguments on this system."))
(unless (boundp 'invocation-directory) (defvar invocation-directory "/usr/bin/"))
(unless (boundp 'invocation-name) (defvar invocation-name "emacs"))
(unless (boundp 'user-full-name)
  (defvar user-full-name (or (getenv "USER") "user")))
(unless (boundp 'enable-multibyte-characters) (defvar enable-multibyte-characters t))

;; --- misc core ---
(unless (boundp 'lisp-mode-symbol-regexp)
  (defvar lisp-mode-symbol-regexp "\\(?:\\sw\\|\\s_\\|\\\\.\\)+"))
(unless (boundp 'completion-ignored-extensions)
  (defvar completion-ignored-extensions '(".o" ".elc" "~" ".bin" ".obj")))
(unless (boundp 'face-attribute-name-alist) (defvar face-attribute-name-alist nil))
(unless (boundp 'frameset-filter-alist) (defvar frameset-filter-alist nil))
(unless (boundp 'emacs-easy-mmode--standalone-p) (defvar emacs-easy-mmode--standalone-p t))
(unless (boundp 'flycheck-this-emacs-executable) (defvar flycheck-this-emacs-executable nil))

;; --- mode-line value var (stock default is nil; a VALUE var, not a keymap,
;; so filling it cannot shadow a package's real map like the DEFERRED entries
;; above).  `global-mode-string' is read by mode-line construction in many
;; packages and signalled void-variable in the full-init audit. ---
(unless (boundp 'global-mode-string) (defvar global-mode-string nil))

;; GNU bindings.el's standard construct.  Preserve user/customized values;
;; mode-line packages append to this even in a headless library consumer.

;; --- password prompt words (stock international/mule-conf default) ---
;; `comint', `eshell' and `tramp' build their password prompt regexps from
;; this variable.  The headless bootstrap does not load the full
;; `international/mule-conf.el', but those packages still use the same
;; stock list when they are loaded individually.
(unless (boundp 'password-word-equivalents)
  (defvar password-word-equivalents
    '("password" "passcode" "passphrase" "pass phrase" "pin"
      "decryption key" "encryption key"
      "암호" "パスワード" "ପ୍ରବେଶ ସଙ୍କେତ" "ពាក្យសម្ងាត់"
      "adgangskode" "contraseña" "contrasenya" "geslo" "hasło"
      "heslo" "iphasiwedi" "jelszó" "lösenord" "lozinka"
      "mật khẩu" "mot de passe" "parola" "pasahitza" "passord"
      "passwort" "pasvorto" "salasana" "senha" "slaptažodis"
      "wachtwoord" "كلمة السر" "ססמה" "лозинка" "пароль"
      "गुप्तशब्द" "शब्दकूट" "પાસવર્ડ" "సంకేతపదము" "ਪਾਸਵਰਡ"
      "ಗುಪ್ತಪದ" "கடவுச்சொல்" "അടയാളവാക്ക്" "গুপ্তশব্দ"
      "পাসওয়ার্ড" "රහස්පදය" "密码" "密碼")
    "List of words equivalent to password in process prompts.
This is the stock GNU Emacs default used by Shell, Eshell and Tramp.
Callers should bind `case-fold-search' to t when matching these words."))
(unless (boundp 'password-colon-equivalents)
  (defvar password-colon-equivalents
    '(58 65306 65109 65043 6102)
    "Characters equivalent to a trailing colon in password prompts.
This is the stock GNU Emacs default used by Comint and Tramp."))

;; `non-essential' is a dynamic guard used by Tramp and other file/network
;; consumers to suppress prompts and connection attempts during background
;; probes.  It is normally defined by `simple.el', which headless startup
;; loads lazily.
(unless (boundp 'non-essential)
  (defvar non-essential nil
    "Non-nil means an operation is optional and must avoid prompting."))

;; --- minor-mode state vars (read before their define-minor-mode sets them) ---
(unless (boundp 'evil-mode) (defvar evil-mode nil))
(unless (boundp 'mouse-wheel-mode) (defvar mouse-wheel-mode nil))

;; --- input method state (headless: no input method active) ---
(unless (boundp 'current-input-method)
  (defvar current-input-method nil
    "The current input method for reading text, or nil for none."))
(unless (boundp 'current-input-method-title)
  (defvar current-input-method-title nil
    "Mode-line title of the current input method, or nil."))

;; T79: the rest of GNU's input-method/mule-cmds.el variable surface.
;; This runtime never registers a LEIM/Quail input method, so
;; `input-method-alist' stays permanently empty and every value below is
;; the real stock GNU default (`keyboard.c'/`mule-cmds.el'), not an
;; invented headless placeholder -- confirmed against host Emacs 31.1
;; (`emacs -Q --batch'), including the surprising real C default for
;; `input-method-function' (the function `list', not nil: applying it to
;; a just-read character returns a one-element list containing that same
;; character unchanged, which is GNU's built-in identity no-op for "no
;; input method is translating this keystroke").  `evil-core.el's
;; `evil-local-mode' reads `deactivate-current-input-method-function'
;; directly in a `when' guard while switching evil states; that bare
;; variable reference is what signalled `void-variable' before this fix.
(unless (boundp 'default-input-method)
  (defvar default-input-method nil
    "Default input method for multilingual text (a string), or nil.
This is the input method activated automatically by the command
`toggle-input-method'."))
(unless (boundp 'input-method-alist)
  (defvar input-method-alist nil
    "Alist of input method names vs how to use them.
Each element has the form (INPUT-METHOD LANGUAGE-ENV ACTIVATE-FUNC TITLE
DESCRIPTION ARGS...); see `register-input-method'.  No LEIM/Quail input
method is ever registered in this headless runtime, so this alist stays
empty -- `register-input-method', if a package calls it, still appends
to it normally."))
(put 'input-method-alist 'risky-local-variable t)
(unless (boundp 'input-method-function)
  (defvar input-method-function 'list
    "If non-nil, the function that implements the current input method.
It is called with one argument, a just-read character; it should return
a list of zero or more events to use as input.  The real GNU default
(with no input method active) is the function `list', which trivially
returns the character unchanged as a one-element list -- not nil."))
(unless (boundp 'input-method-verbose-flag)
  (defvar input-method-verbose-flag 'default
    "A flag to control extra guidance given by input methods.
Stock GNU default is the symbol `default'; irrelevant without an
active input method, but declared with its real value for parity."))
(unless (boundp 'input-method-highlight-flag)
  (defvar input-method-highlight-flag t
    "Non-nil means input methods highlight partially-entered text.
Stock GNU default is t; irrelevant without an active input method, but
declared with its real value for parity."))
(unless (boundp 'input-method-activate-hook)
  (defvar input-method-activate-hook nil
    "Normal hook run just after an input method is activated."))
(unless (boundp 'input-method-deactivate-hook)
  (defvar input-method-deactivate-hook nil
    "Normal hook run just after an input method is deactivated."))
(unless (boundp 'deactivate-current-input-method-function)
  (defvar deactivate-current-input-method-function nil
    "Function to call for deactivating the current input method.
Every input method should set this to an appropriate value when
activated; this function is then called with no argument.  It is set
back to nil by `deactivate-input-method'."))
(unless (boundp 'describe-current-input-method-function)
  (defvar describe-current-input-method-function nil
    "Function to call for describing the current input method.
This function is called with no argument."))

;; --- input method commands (headless: same "no LEIM/Quail method is
;; ever registered" constraint as the variables above) ---
;;
;; `activate-input-method'/`deactivate-input-method' mirror GNU's real
;; `mule-cmds.el' control flow: deactivating when no method is active is
;; an honest no-op that leaves `current-input-method' at nil; activating
;; a concrete (non-nil) INPUT-METHOD looks it up in `input-method-alist',
;; which is always empty here, so it signals exactly as GNU does for an
;; unregistered name -- confirmed against host Emacs 31.1
;; (`(activate-input-method "no-such-method")' => `(error "Can't
;; activate input method \\='no-such-method\\='")').
(unless (fboundp 'activate-input-method)
  (defun activate-input-method (input-method)
    "Switch to input method INPUT-METHOD for the current buffer.
If some other input method is already active, turn it off first.
If INPUT-METHOD is nil, deactivate any current input method."
    (when (and input-method (symbolp input-method))
      (setq input-method (symbol-name input-method)))
    (when (and current-input-method
               (not (string= current-input-method input-method)))
      (deactivate-input-method))
    (unless (or current-input-method (null input-method))
      (let ((slot (assoc input-method input-method-alist)))
        (unless slot
          (error "Can't activate input method `%s'" input-method))
        (setq current-input-method-title nil)
        (let ((func (nth 2 slot)))
          (cond
           ((functionp func) (apply func input-method (nthcdr 5 slot)))
           ((and (consp func) (symbolp (car func)) (symbolp (cdr func)))
            (require (cdr func))
            (apply (car func) input-method (nthcdr 5 slot)))
           (t (error "Can't activate input method `%s'" input-method))))
        (setq current-input-method input-method)
        (or (stringp current-input-method-title)
            (setq current-input-method-title (nth 3 slot)))
        (run-hooks 'input-method-activate-hook)
        (force-mode-line-update)))
    nil))
(unless (fboundp 'deactivate-input-method)
  (defun deactivate-input-method ()
    "Turn off the current input method."
    (when current-input-method
      (setq input-method-function nil
            current-input-method-title nil)
      (when deactivate-current-input-method-function
        (funcall deactivate-current-input-method-function))
      (run-hooks 'input-method-deactivate-hook)
      (setq current-input-method nil)
      (force-mode-line-update))
    nil))
;; Guarded like every other definition in this file, so host Emacs
;; (where `set-input-method' is already a real function, defined in
;; `mule-cmds.el') keeps its own primitive when this file is `require'd
;; directly, e.g. by the host ERT parity tests.  `src/emacs-stub.el'
;; also carries a headless
;; no-op stub for `set-input-method'
;; (`(defun set-input-method (&rest _) nil)'); this file is placed
;; ahead of it in the standalone bootstrap bundle (`core-vars' is
;; forced immediately before `emacs-vars.el', itself far earlier than
;; `emacs-stub.el' -- see `scripts/build-nelisp-bootstrap.el'), so the
;; real implementation below defines first and the later stub's own
;; `unless fboundp' guard then skips -- verified empirically on the
;; standalone (`(set-input-method "no-such-method")' signals, it does
;; not silently return nil).
(unless (fboundp 'set-input-method)
  (defun set-input-method (input-method &optional _interactive)
    "Select and activate input method INPUT-METHOD for the current buffer.
This also sets the default input method to the one you specify.
If INPUT-METHOD is nil, this function turns off the input method."
    (activate-input-method input-method)
    (setq default-input-method input-method)
    default-input-method))

;; --- headless display-hint functions -----------------------------------
;; Redisplay requests report whether a target was found even in batch mode.
;; Invalidate the substrate's cache when a redisplay handle is active.
;; Guarded with `fboundp' so a real GUI build keeps its native primitives.
(unless (fboundp 'force-window-update)
  (defun force-window-update (&optional object)
    "Force windows displaying OBJECT to be updated on next redisplay.
OBJECT may be a live window, a buffer, or a buffer name.  Nil requests
an update of all windows.  Return t if an update was requested, and nil
if OBJECT does not identify a displayed buffer or a live window."
    (let ((handle (and (boundp 'emacs-redisplay--current-handle)
                       emacs-redisplay--current-handle)))
      (cond
       ((null object)
        (when handle
          (emacs-redisplay-mark-frame-dirty handle))
        t)
       ((window-live-p object)
        (when handle
          (emacs-redisplay-mark-window-dirty handle object))
        t)
       ((or (bufferp object) (stringp object))
        (let ((window (get-buffer-window object t)))
          (when window
            (when handle
              (let ((buffer (window-buffer window)))
                (dolist (target (window-list-1 nil t t))
                  (when (eq (window-buffer target) buffer)
                    (emacs-redisplay-mark-window-dirty handle target)))))
            t)))
       (t nil)))))
(unless (fboundp 'set-window-fringes)
  (defun set-window-fringes (window &optional left right outside persistent)
    "Set the fringe widths of WINDOW; return t if anything changed.
A terminal or batch window has no fringes, so nothing is stored there."
    (let ((win (or window (selected-window))))
      (unless (window-live-p win)
        (signal 'wrong-type-argument (list 'window-live-p win)))
      (and (display-graphic-p (window-frame win))
           (emacs-window--set-fringes win left right outside persistent)))))

;; --- terminal speed (GNU dispnew.c) ---
;; `isearch.el' reads `baud-rate' on every search step (the slow-terminal
;; `search-slow-speed' check).  A batch Emacs 31.1 reports 0.
(unless (boundp 'baud-rate)
  (defvar baud-rate 0
    "The output baud rate of the terminal (0 when there is no tty)."))

;; GNU minibuf.c `minibuffer-message-timeout' (DEFVAR_LISP, default 2): a
;; C-level variable that no Lisp file defines.  isearch.el saves and
;; rebinds it on every `isearch-mode' entry.
(unless (boundp 'minibuffer-message-timeout)
  (defvar minibuffer-message-timeout 2
    "How long to display an echo-area message when the minibuffer is active."))

;; GNU keyboard.c `last-event-frame': the frame of the last input event
;; (nil before any event, `macro' for keyboard-macro events).  isearch.el
;; reads it to decide whether a search was typed on a text terminal.
(unless (boundp 'last-event-frame)
  (defvar last-event-frame nil
    "The frame in which the most recently read event occurred."))

;; GNU term.c `system-uses-terminfo' (DEFVAR_BOOL; 1 on TERMINFO builds,
;; which includes GNU/Linux).  comint.el reads it when it builds the
;; TERM/TERMINFO environment of a subprocess.
(unless (boundp 'system-uses-terminfo)
  (defvar system-uses-terminfo t
    "Non-nil means the system uses terminfo rather than termcap."))

;; GNU's `get' reads `overriding-plist-environment' first, which only the byte
;; compiler binds: that is how a file uses a `pcase' macro it defines itself.
;; Here `get' is native, so the one reader which needs it looks there.
(defun emacs-pcase--overriding-macroexpander (symbol)
  "Return SYMBOL's `pcase' macroexpander from `overriding-plist-environment'."
  (and (boundp 'overriding-plist-environment)
       (plist-get (cdr (assq symbol overriding-plist-environment))
                  'pcase-macroexpander)))

(with-eval-after-load 'pcase
  (advice-add 'pcase--get-macroexpander :before-until
              #'emacs-pcase--overriding-macroexpander))

(provide 'emacs-parity-core-vars)

;;; emacs-parity-core-vars.el ends here

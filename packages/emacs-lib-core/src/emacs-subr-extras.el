;;; emacs-subr-extras.el --- subr.el primitive shims for cl-lib bootstrap  -*- lexical-binding: t; -*-

;; Phase B2 (= Doc anvil-runtime pure-elisp roadmap, 2026-05-09)
;;
;; Standalone NeLisp ships nelisp-stdlib's string-prefix-p /
;; string-suffix-p / split-string / plist-get etc., but four
;; primitives that vendor `cl-lib.el' / `subr-x.el' reach for at
;; load time are missing:
;;
;;   `number-sequence' / `assoc-default' / `string-join' /
;;   `member-ignore-case'
;;
;; Plus the four-level `caaaar' .. `cddddr' family — fifteen entries
;; (`cadddr' is provided by NeLisp itself; the other 15 are absent).
;; `cl-lib.el' line 424 onwards does `(defalias 'cl-caaaar 'caaaar)'
;; etc. and trips `void-function caaaar' on standalone NeLisp without
;; them.
;;
;; Those nineteen `defun's are gathered here so `(require 'cl-lib)' /
;; `(require 'subr-x)' load cleanly.  Once that is in place, the rest
;; of the `anvil-server.el' load chain (= json + anvil-server-metrics
;; + anvil-server itself) goes through.  See memory entry
;; `project_anvil_runtime_phase_b1_breakthroughs' for the full audit.
;;
;; Each shim is gated on `unless (fboundp ...)' so loading under
;; host Emacs is a cheap no-op.

;;; Code:

;; ---- subr.el primitives missing from nelisp-stdlib ----

(unless (fboundp 'number-sequence)
  (defun number-sequence (from &optional to inc)
    "Return a sequence of numbers from FROM to TO (inclusive) by INC.
INC defaults to 1.  TO can be nil (= return single-element list).
Negative INC is supported when FROM > TO."
    (let ((step (or inc 1))
          (acc nil)
          (cur from))
      (cond
       ((null to) (list from))
       ((> step 0)
        (while (<= cur to)
          (setq acc (cons cur acc))
          (setq cur (+ cur step)))
        (nreverse acc))
       (t
        (while (>= cur to)
          (setq acc (cons cur acc))
          (setq cur (+ cur step)))
        (nreverse acc))))))

(unless (fboundp 'assoc-default)
  (defun assoc-default (key alist &optional test default)
    "Find object KEY in pseudo-alist ALIST.
Each ALIST entry is either a cons (KEY . VALUE) or a bare KEY.
TEST is called with the element (or its car) and KEY; defaults
to `equal'.  When a match is found, return the cdr if the
element is a cons, otherwise DEFAULT.  When no element matches,
return nil."
    (let (found
          (tail alist)
          value)
      (while (and tail (not found))
        (let ((elt (car tail)))
          (when (and elt
                     (funcall (or test #'equal)
                              (if (consp elt) (car elt) elt)
                              key))
            (setq found t)
            (setq value (if (consp elt) (cdr elt) default))))
        (setq tail (cdr tail)))
      value)))

(unless (fboundp 'string-join)
  (defun string-join (strings &optional separator)
    "Join all STRINGS using SEPARATOR (default empty string)."
    (mapconcat #'identity strings (or separator ""))))

(unless (fboundp 'md5)
  (defun md5 (object &optional start end coding-system noerror)
    "Return the MD5 digest of OBJECT, a string or buffer.
START and END delimit characters.  CODING-SYSTEM specifies the encoding;
NOERROR permits falling back to raw text for an invalid coding system."
    (unless (or (stringp object) (bufferp object))
      (signal 'error (list "Invalid object argument" object)))
    (let* ((buffer (bufferp object))
           (text
            (if buffer
                (with-current-buffer object
                  (let ((from (or start (point-min)))
                        (to (or end (point-max))))
                    (dolist (position (list from to))
                      (unless (or (integerp position) (markerp position))
                        (signal 'wrong-type-argument
                                (list 'integer-or-marker-p position))))
                    (when (markerp from) (setq from (marker-position from)))
                    (when (markerp to) (setq to (marker-position to)))
                    (unless (and from to)
                      (signal 'error '("Marker does not point anywhere")))
                    (unless (and (<= (point-min) from (point-max))
                                 (<= (point-min) to (point-max)))
                      (signal 'args-out-of-range (list from to)))
                    (when (> from to)
                      (let ((swap from)) (setq from to to swap)))
                    (buffer-substring-no-properties from to)))
              (substring object (or start 0) end)))
           (coding
            (or coding-system
                (and buffer
                     (with-current-buffer object
                       (or (and (boundp 'coding-system-for-write)
                                coding-system-for-write)
                           (and (boundp 'buffer-file-coding-system)
                                buffer-file-coding-system))))
                (if (multibyte-string-p text)
                    (coding-system-priority-list t)
                  'raw-text))))
      (unless (coding-system-p coding)
        (if noerror
            (setq coding 'raw-text)
          (signal 'coding-system-error (list coding))))
      ;; GNU validates the coding system but hashes unibyte text unchanged.
      ;; Raw text preserves the internal byte representation of multibyte text.
      (secure-hash 'md5
                   (cond
                    ((not (multibyte-string-p text)) text)
                    ((eq coding 'raw-text) (string-as-unibyte text))
                    (t (encode-coding-string text coding)))))))

(defun emacs-subr-extras--process-id-syscall (x86-64 aarch64)
  "Return the id from syscall number X86-64 or Linux AARCH64, else 1000.
macOS takes the numbers of Linux x86-64."
  (if (and (memq system-type '(gnu/linux darwin)) (fboundp 'syscall-direct)
           (boundp 'system-configuration))
      (let ((id (syscall-direct (if (and (eq system-type 'gnu/linux)
                                         (string-prefix-p "aarch64"
                                                          system-configuration))
                                    aarch64
                                  x86-64)
                                0 0 0 0 0 0)))
        (if (>= id 0) id 1000))
    1000))

;; On the standalone runtime these replace any earlier placeholder.
(when (or (fboundp 'nelisp--repr) (not (fboundp 'user-uid)))
  (defun user-uid ()
    "Return the effective uid, as `geteuid' answers."
    (emacs-subr-extras--process-id-syscall 107 175)))

(when (or (fboundp 'nelisp--repr) (not (fboundp 'user-real-uid)))
  (defun user-real-uid ()
    "Return the real uid, as `getuid' answers."
    (emacs-subr-extras--process-id-syscall 102 174)))

(when (or (fboundp 'nelisp--repr) (not (fboundp 'group-gid)))
  (defun group-gid ()
    "Return the effective gid."
    (emacs-subr-extras--process-id-syscall 108 177)))

(defun emacs-subr-extras--uid (uid)
  "Convert UID to an unsigned 32-bit user ID, or signal GNU's error."
  (let ((value uid))
    (when (consp value)
      (let ((high (car value))
            (low (if (consp (cdr value)) (cadr value) (cdr value)))
            (tail (and (consp (cdr value)) (cddr value))))
        ;; The obsolete (HIGH MIDDLE . LOW) representation appends a
        ;; 16-bit LOW component.  A valid LOW selects that format; otherwise GNU
        ;; treats the first two components as a pair of 16-bit integers.
        (setq value
              (and (integerp high) (integerp low)
                   (<= 0 high 65535) (<= 0 low 65535)
                   (if (and (integerp tail) (<= 0 tail 65535))
                       ;; A nonzero HIGH cannot fit an unsigned 32-bit UID.
                       (and (= high 0) (+ (* low 65536) tail))
                     (+ (* high 65536) low))))))
    (unless (and (numberp value) (<= 0 value #xffffffff)
                 (or (integerp value) (= value (truncate value))))
      (signal 'error
              '("Not an in-range integer, integral float, or cons of integers")))
    (truncate value)))

(defun emacs-subr-extras--passwd (key)
  "Look up KEY in the operating system's user database.
Return the colon-separated account fields, or nil for an unknown account."
  (with-temp-buffer
    ;; GNU asks the C library: the caller's directory does not matter.
    (setq default-directory "/")
    (when (eq (call-process "getent" nil t nil "passwd"
                            (if (stringp key) key (number-to-string key)))
              0)
      (let ((fields (split-string (buffer-string) ":")))
        ;; getent also accepts numeric keys; a string key names a login.
        (when (and (>= (length fields) 7)
                   (or (not (stringp key)) (equal key (car fields))))
          fields)))))

(when (fboundp 'nl-ffi-call)
  (when (or (not (fboundp 'user-login-name))
            (get 'user-login-name 'emacs-stub-bulk))
    (defun user-login-name (&optional uid)
      "Return the current login name, or the login name belonging to UID.
An unknown numeric user ID returns nil."
      (if (null uid)
          (if (boundp 'user-login-name)
              (symbol-value 'user-login-name)
            (or (getenv "LOGNAME") (getenv "USER")
		(car (emacs-subr-extras--passwd (user-uid)))))
	(car (emacs-subr-extras--passwd
              (emacs-subr-extras--uid uid)))))
    (put 'user-login-name 'emacs-stub-bulk nil)))

(unless (fboundp 'user-real-login-name)
  (defun user-real-login-name ()
    "Return the current real login name for standalone consumers."
    (user-login-name)))

(when (fboundp 'nl-ffi-call)
  (when (or (not (fboundp 'user-full-name))
            (eq (symbol-function 'user-full-name) 'nelisp--unbound-marker))
    (defun user-full-name (&optional uid)
      "Return the current full name, or the full name of UID.
UID may be a numeric user ID or a login name.  Unknown users return nil."
      (if (and (null uid) (boundp 'user-full-name))
          (symbol-value 'user-full-name)
	(unless (or (null uid) (stringp uid) (numberp uid))
          (signal 'error '("Invalid UID specification")))
	(let* ((key (if (stringp uid) uid
                      (emacs-subr-extras--uid (or uid (user-uid)))))
               (fields (emacs-subr-extras--passwd key)))
          (if fields
              (let* ((name (car (split-string (nth 4 fields) ",")))
                     (login (car fields))
                     (capitalized (if (= (length login) 0) login
                                    (concat (upcase (substring login 0 1))
                                            (substring login 1)))))
		(replace-regexp-in-string "&" capitalized (or name "") t t))
            (and (null uid) "unknown")))))))

(defun emacs-subr-extras-initialize-user-identity ()
  "Initialize the current user and mail identity from the running process."
  ;; Write the dynamic bindings without adding file-wide lexical
  ;; declarations to the concatenated bootstrap source.
  (let ((uid (user-uid)))
    (set 'user-login-name
         (or (getenv "LOGNAME") (getenv "USER")
             (condition-case nil (user-login-name uid) (file-error nil))
             "unknown"))
    (set 'user-full-name
         (or (getenv "NAME")
             (condition-case nil (user-full-name uid) (file-error nil))
             "unknown"))
    (set 'user-mail-address
         (or (getenv "EMAIL")
             (concat (symbol-value 'user-login-name) "@"
                     (or (and (boundp 'mail-host-address)
                              (symbol-value 'mail-host-address))
                         (system-name)))))))

;; ---- length comparison primitives (Emacs 29+ C builtins) ----
;; Vendor packages (and modern subr-x users) call `length<' / `length=' /
;; `length>' pervasively.  For lists these walk at most LENGTH cells instead
;; of computing the full length, so they stay correct on long lists; arrays
;; fall back to `length'.

;; ---- value< : standard value order (Emacs 30 C builtin) ----
;; A total-ish order over like-typed values; `sort' and friends rely on it.
;; Covers numbers, strings, symbols, and conses/arrays lexicographically.

;; ---- four-level caaaar..cddddr (cadddr is NeLisp builtin) ----

(unless (fboundp 'caaaar) (defun caaaar (x) (car (car (car (car x))))))
(unless (fboundp 'caaadr) (defun caaadr (x) (car (car (car (cdr x))))))
(unless (fboundp 'caadar) (defun caadar (x) (car (car (cdr (car x))))))
(unless (fboundp 'caaddr) (defun caaddr (x) (car (car (cdr (cdr x))))))
(unless (fboundp 'cadaar) (defun cadaar (x) (car (cdr (car (car x))))))
(unless (fboundp 'cadadr) (defun cadadr (x) (car (cdr (car (cdr x))))))
(unless (fboundp 'caddar) (defun caddar (x) (car (cdr (cdr (car x))))))
(unless (fboundp 'cdaaar) (defun cdaaar (x) (cdr (car (car (car x))))))
(unless (fboundp 'cdaadr) (defun cdaadr (x) (cdr (car (car (cdr x))))))
(unless (fboundp 'cdadar) (defun cdadar (x) (cdr (car (cdr (car x))))))
(unless (fboundp 'cdaddr) (defun cdaddr (x) (cdr (car (cdr (cdr x))))))
(unless (fboundp 'cddaar) (defun cddaar (x) (cdr (cdr (car (car x))))))
(unless (fboundp 'cddadr) (defun cddadr (x) (cdr (cdr (car (cdr x))))))
(unless (fboundp 'cdddar) (defun cdddar (x) (cdr (cdr (cdr (car x))))))
(unless (fboundp 'cddddr) (defun cddddr (x) (cdr (cdr (cdr (cdr x))))))

;; ---- if-let* / when-let* / if-let / when-let (subr.el 2626+) ----
;;
;; In modern Emacs these macros live in `subr.el' (NOT `subr-x.el')
;; and are preloaded at dump time so callers never `require' them
;; explicitly.  Standalone NeLisp does not preload `subr.el', so
;; `(void-function if-let*)' fires for any anvil-*.el module that
;; uses the macro.  The minimal expansion below is sufficient for
;; the spec form `((SYM VALFORM) ...)' that anvil-server.el and
;; friends actually use; the obsolete bare-symbol shorthand is not
;; supported.

(defun emacs-subr-extras--build-if-let (varlist then else)
  "Build the expansion for `if-let*'.  VARLIST is a list of
`(SYM VALFORM)' entries (or bare SYM, treated as `(SYM SYM)').
Returns a sexp that evaluates THEN when every binding is non-nil
and ELSE (a list of forms to splice into a `progn') otherwise."
  (let ((else-form (if else (cons 'progn else) nil))
        (continuation then)
        (entries (reverse varlist)))
    (while entries
      (let* ((entry (car entries))
             (sym (if (consp entry) (car entry) entry))
             (val (if (consp entry) (cadr entry) entry)))
        (setq continuation
              `(let ((,sym ,val))
                 (if ,sym ,continuation ,else-form))))
      (setq entries (cdr entries)))
    continuation))

(unless (fboundp 'if-let*)
  (defmacro if-let* (varlist then &rest else)
    "If all bindings in VARLIST evaluate non-nil, eval THEN, else ELSE.
Each VARLIST entry is `(SYMBOL VALUEFORM)' or just `SYMBOL'.  Bindings
are sequential — later forms see earlier symbols."
    (declare (indent 2))
    (emacs-subr-extras--build-if-let varlist then else)))

(unless (fboundp 'when-let*)
  (defmacro when-let* (varlist &rest body)
    "Bind variables sequentially per VARLIST and eval BODY when all bindings are non-nil."
    (declare (indent 1))
    `(if-let* ,varlist (progn ,@body))))

(unless (fboundp 'if-let)
  (defalias 'if-let 'if-let*
    "Compatibility alias for `if-let*' (= deprecated bare-symbol form
not supported in this minimal port)."))

(unless (fboundp 'when-let)
  (defalias 'when-let 'when-let*
    "Compatibility alias for `when-let*'."))

;; ---- interactive-context primitives ----
;;
;; GNU subr.el defines this hook; nadvice.el adds to it.  Define it here so
;; it is special like in GNU (a later `add-hook' would only set a value).
(defvar called-interactively-p-functions nil
  "Special hook called to skip special frames in `called-interactively-p'.")

;; Verbatim from GNU 31.1 subr.el, on top of `backtrace-frame'.
(unless (fboundp 'called-interactively-p)
(defun called-interactively-p (&optional kind)
  "Return t if the containing function was called by `call-interactively'.
If KIND is `interactive', then return t only if the call was made
interactively by the user, i.e. not in `noninteractive' mode nor
when `executing-kbd-macro'.
If KIND is `any', on the other hand, it will return t for any kind of
interactive call, including being called as the binding of a key or
from a keyboard macro, even in `noninteractive' mode.

This function is very brittle, it may fail to return the intended result when
the code is debugged, advised, or instrumented in some form.  Some macros and
special forms (such as `condition-case') may also sometimes wrap their bodies
in a `lambda', so any call to `called-interactively-p' from those bodies will
indicate whether that lambda (rather than the surrounding function) was called
interactively.

Instead of using this function, it is cleaner and more reliable to give your
function an extra optional argument whose `interactive' spec specifies
non-nil unconditionally (\"p\" is a good way to do this), or via
\(not (or executing-kbd-macro noninteractive)).

The only known proper use of `interactive' for KIND is in deciding
whether to display a helpful message, or how to display it.  If you're
thinking of using it for any other purpose, it is quite likely that
you're making a mistake.  Think: what do you want to do when the
command is called from a keyboard macro?"
  (declare (advertised-calling-convention (kind) "23.1"))
  (when (not (and (eq kind 'interactive)
                  (or executing-kbd-macro noninteractive)))
    (let* ((i 1) ;; 0 is the called-interactively-p frame.
           frame nextframe
           (get-next-frame
            (lambda ()
              (setq frame nextframe)
              (setq nextframe (backtrace-frame i 'called-interactively-p))
              ;; (message "Frame %d = %S" i nextframe)
              (setq i (1+ i)))))
      (funcall get-next-frame) ;; Get the first frame.
      (while
          ;; FIXME: The edebug and advice handling should be made modular and
          ;; provided directly by edebug.el and nadvice.el.
          (progn
            ;; frame    =(backtrace-frame i-2)
            ;; nextframe=(backtrace-frame i-1)
            (funcall get-next-frame)
            ;; `pcase' would be a fairly good fit here, but it sometimes moves
            ;; branches within local functions, which then messes up the
            ;; `backtrace-frame' data we get,
            (or
             ;; Skip special forms (from non-compiled code).
             (and frame (null (car frame)))
             ;; Skip also `interactive-p' (because we don't want to know if
             ;; interactive-p was called interactively but if its caller was).
             (eq (nth 1 frame) 'interactive-p)
             ;; Skip package-specific stack-frames.
             (let ((skip (run-hook-with-args-until-success
                          'called-interactively-p-functions
                          i frame nextframe)))
               (pcase skip
                 ('nil nil)
                 (0 t)
                 (_ (setq i (+ i skip -1)) (funcall get-next-frame)))))))
      ;; Now `frame' should be "the function from which we were called".
      (pcase (cons frame nextframe)
        ;; No subr calls `interactive-p', so we can rule that out.
        (`((,_ ,(pred (lambda (f) (subr-primitive-p (indirect-function f)))) . ,_) . ,_) nil)
        ;; In case #<subr funcall-interactively> without going through the
        ;; `funcall-interactively' symbol (bug#3984).
        (`(,_ . (t ,(pred (lambda (f)
                            (eq internal--funcall-interactively
                                (indirect-function f))))
                   . ,_))
         t)))))
)

(unless (fboundp 'apply-partially)
  (defun apply-partially (fun &rest args)
    "Return a function that calls FUN with leading ARGS plus its callers' args."
    (lambda (&rest more) (apply fun (append args more)))))

(unless (fboundp 'ignore-errors)
  (defmacro ignore-errors (&rest body)
    "Eval BODY, returning nil if any error is signalled."
    (declare (indent 0))
    `(condition-case nil (progn ,@body) (error nil))))

(unless (fboundp 'ignore)
  (defun ignore (&rest _ignored)
    "Do nothing and return nil — for use as a callback that disregards args."
    nil))

;; ---- byte-compile-only metadata declarations ----
;;
;; `declare-function' is a byte-compiler hint in stock Emacs and a
;; runtime no-op.  Vendor `anvil-server.el' / `cl-extra.el' and many
;; subr-derived files put these at top level; standalone NeLisp has
;; no byte compiler, so the simplest thing is to register a no-op
;; macro that swallows the args.

(unless (fboundp 'declare-function)
  (defmacro declare-function (&rest _args)
    "No-op stub for the byte-compiler hint `declare-function'."
    nil))

;; ---- Compiler-macro helper for `cXXr' family ----
;;
;; Vendor `cl-macs.el' references `internal--compiler-macro-cXXr'
;; (= subr.el line 598) as a compiler-macro for the entire car/cdr
;; composition family.  Without it `(load cl-macs.el)' silently
;; truncates partway through — `cl-letf' / `cl-defstruct' register
;; but `cl-callf' / `cl-callf2' (= line 2886+) never get defined,
;; which then breaks `cl-incf' expansion at runtime.  Port verbatim
;; from subr.el so the cXXr forms collapse to nested car/cdr at
;; compile time.

(unless (fboundp 'internal--compiler-macro-cXXr)
  (defun internal--compiler-macro-cXXr (form x)
    (let* ((head (car form))
           (n (symbol-name head))
           (i (- (length n) 2)))
      (if (not (string-match "c[ad]+r\\'" n))
          (if (and (fboundp head) (symbolp (symbol-function head)))
              (internal--compiler-macro-cXXr
               (cons (symbol-function head) (cdr form)) x)
            (error "Compiler macro for cXXr applied to non-cXXr form"))
        (while (> i (match-beginning 0))
          (setq x (list (if (eq (aref n i) ?a) 'car 'cdr) x))
          (setq i (1- i)))
        x))))

;; Doc 06 B3: event-modifiers / event-basic-type / event-convert-list.
;; Modifier bit values (low to high); control on a letter and an uppercase
;; letter are encoded specially as in Emacs.  Modifier-list *order* may differ
;; from the host (callers use `memq'); values and basic types match.
(defconst emacs-subr-extras--event-modifier-bits
  '((alt . 4194304) (super . 8388608) (hyper . 16777216)
    (shift . 33554432) (control . 67108864) (meta . 134217728)))

(defconst emacs-subr-extras--event-modifier-prefixes
  '((?A . alt) (?C . control) (?H . hyper) (?M . meta) (?S . shift) (?s . super)))

(defun emacs-subr-extras--split-symbol-modifiers (sym)
  "Return (MODS . BASE-STRING) by stripping leading X- prefixes from SYM."
  (let ((name (symbol-name sym)) (mods nil) (done nil))
    (while (not done)
      (if (and (>= (length name) 2)
               (eq (aref name 1) ?-)
               (assq (aref name 0) emacs-subr-extras--event-modifier-prefixes))
          (progn
            (push (cdr (assq (aref name 0)
                             emacs-subr-extras--event-modifier-prefixes))
                  mods)
            (setq name (substring name 2)))
        (setq done t)))
    (cons (nreverse mods) name)))

(defun emacs-subr-extras-event-modifiers (event)
  "Return the list of modifier symbols of EVENT (a char or key symbol)."
  (cond
   ((symbolp event) (car (emacs-subr-extras--split-symbol-modifiers event)))
   ((integerp event)
    (let ((mods nil) (base event))
      (dolist (cell emacs-subr-extras--event-modifier-bits)
        (when (/= 0 (logand event (cdr cell)))
          (push (car cell) mods)
          (setq base (- base (cdr cell)))))
      (cond
       ((and (>= base 1) (<= base 31)) (push 'control mods))
       ((and (>= base ?A) (<= base ?Z)) (push 'shift mods)))
      mods))
   (t nil)))

(defun emacs-subr-extras-event-basic-type (event)
  "Return the base type of EVENT (modifiers stripped)."
  (cond
   ((symbolp event)
    (intern (cdr (emacs-subr-extras--split-symbol-modifiers event))))
   ((integerp event)
    (let ((base event))
      (dolist (cell emacs-subr-extras--event-modifier-bits)
        (when (/= 0 (logand event (cdr cell)))
          (setq base (- base (cdr cell)))))
      (cond
       ((and (>= base 1) (<= base 26)) (+ base 96))
       ((and (>= base 27) (<= base 31)) (+ base 64))
       ((and (>= base ?A) (<= base ?Z)) (+ base 32))
       (t base))))
   (t event)))

(defun emacs-subr-extras-event-convert-list (list)
  "Convert LIST (MODIFIERS... BASE) into an event (char or key symbol)."
  (let ((base (car (last list)))
        (mods (butlast list)))
    (if (integerp base)
        (let ((c base) (m (copy-sequence mods)))
          (when (and (memq 'control m) (>= c ?a) (<= c ?z))
            (setq c (- c 96) m (delq 'control m)))
          (when (and (memq 'control m) (>= c ?A) (<= c ?Z))
            (setq c (- c 64) m (delq 'control m)))
          (dolist (mod m)
            (let ((bit (cdr (assq mod emacs-subr-extras--event-modifier-bits))))
              (when bit (setq c (logior c bit)))))
          c)
      (let ((prefix ""))
        (dolist (cell '((alt . "A-") (control . "C-") (hyper . "H-")
                        (meta . "M-") (shift . "S-") (super . "s-")))
          (when (memq (car cell) mods)
            (setq prefix (concat prefix (cdr cell)))))
        (intern (concat prefix (symbol-name base)))))))

(unless (fboundp 'event-modifiers)
  (defun event-modifiers (event) (emacs-subr-extras-event-modifiers event)))
(unless (fboundp 'event-basic-type)
  (defun event-basic-type (event) (emacs-subr-extras-event-basic-type event)))
(when (fboundp 'nl-ffi-call)
  (unless (and (fboundp 'event-convert-list)
               (not (get 'event-convert-list 'emacs-stub-bulk)))
    (defun event-convert-list (list) (emacs-subr-extras-event-convert-list list))
    (put 'event-convert-list 'emacs-stub-bulk nil)))

;; Doc 06 A2: GC statistics API.  The standalone runtime collects automatically
;; at form boundaries and exposes no manual-collect-with-stats primitive, so
;; these provide the host-shaped return structure (counts are placeholders) to
;; unblock callers that depend on the API shape.  Under host Emacs the C
;; builtins win.  `garbage-collect' is stub-aware (it ships as a nil stub).
(when (fboundp 'nl-ffi-call)
  (unless (and (fboundp 'garbage-collect)
               (not (get 'garbage-collect 'emacs-stub-bulk)))
    (defun garbage-collect ()
      "Return a host-shaped garbage-collection statistics list.
The standalone nelisp runtime collects automatically; counts here are
placeholders, but the list structure matches Emacs so callers that index it
work."
      (list '(conses 16 0 0)
            '(symbols 48 0 0)
            '(strings 32 0 0)
            '(string-bytes 1 0)
            '(vectors 16 0)
            '(vector-slots 8 0 0)
            '(floats 8 0 0)
            '(intervals 56 0 0)
            '(buffers 1000 0)))
    (put 'garbage-collect 'emacs-stub-bulk nil)))

(unless (fboundp 'memory-use-counts)
  (defun memory-use-counts ()
    "Return a host-shaped list of seven consing counters (placeholders).
Per-type totals are not exposed by the standalone runtime:
\(CONSES FLOATS VECTOR-CELLS SYMBOLS STRING-CHARS INTERVALS STRINGS)."
    (list 0 0 0 0 0 0 0)))

(provide 'emacs-subr-extras)

;; ---- tree-sitter error symbols (errors are normal symbols, not core funcs) ----

(unless (and (fboundp 'treesit-error)
             (get 'treesit-error 'error-conditions))
  (define-error 'treesit-error "Generic tree-sitter error" 'error))

(unless (and (fboundp 'treesit-font-lock-error)
             (get 'treesit-font-lock-error 'error-conditions))
  (define-error 'treesit-font-lock-error
    "Generic tree-sitter font-lock error" 'treesit-error))

;;;; --- tree-sitter font-lock rules (treesit.el) ----------------------

(unless (fboundp 'treesit-available-p)
  (defun treesit-available-p ()
    "Return t only when the external tree-sitter library is usable."
    (require 'emacs-cc-treesit-1)
    (emacs-cc-treesit-available-p)))

;; GNU subr.el macros that GNU simple.el's `filter-buffer-substring'
;; (hence `kill-region' and every kill command) expands at call time.  Text is
;; GNU Emacs 31.1 subr.el, verbatim, defined only when absent.
(unless (fboundp 'subr--with-wrapper-hook-no-warnings)
(defmacro with-wrapper-hook (hook args &rest body)
  "Run BODY, using wrapper functions from HOOK with additional ARGS.
HOOK is an abnormal hook.  Each hook function in HOOK \"wraps\"
around the preceding ones, like a set of nested `around' advices.

Each hook function should accept an argument list consisting of a
function FUN, followed by the additional arguments in ARGS.

The first hook function in HOOK is passed a FUN that, if it is called
with arguments ARGS, performs BODY (i.e., the default operation).
The FUN passed to each successive hook function is defined based
on the preceding hook functions; if called with arguments ARGS,
it does what the `with-wrapper-hook' call would do if the
preceding hook functions were the only ones present in HOOK.

Each hook function may call its FUN argument as many times as it wishes,
including never.  In that case, such a hook function acts to replace
the default definition altogether, and any preceding hook functions.
Of course, a subsequent hook function may do the same thing.

Each hook function definition is used to construct the FUN passed
to the next hook function, if any.  The last (or \"outermost\")
FUN is then called once."
  (declare (indent 2) (debug (form sexp body))
           (obsolete "use a <foo>-function variable modified by `add-function'."
                     "24.4"))
  `(subr--with-wrapper-hook-no-warnings ,hook ,args ,@body))

(defmacro subr--with-wrapper-hook-no-warnings (hook args &rest body)
  "Like (with-wrapper-hook HOOK ARGS BODY), but without warnings."
  (declare (debug (form sexp def-body)))
  ;; We need those two gensyms because CL's lexical scoping is not available
  ;; for function arguments :-(
  (let ((funs (make-symbol "funs"))
        (global (make-symbol "global"))
        (argssym (make-symbol "args"))
        (runrestofhook (make-symbol "runrestofhook")))
    ;; Since the hook is a wrapper, the loop has to be done via
    ;; recursion: a given hook function will call its parameter in order to
    ;; continue looping.
    `(letrec ((,runrestofhook
               (lambda (,funs ,global ,argssym)
                 ;; `funs' holds the functions left on the hook and `global'
                 ;; holds the functions left on the global part of the hook
                 ;; (in case the hook is local).
                 (if (consp ,funs)
                     (if (eq t (car ,funs))
                         (funcall ,runrestofhook
                                  (append ,global (cdr ,funs)) nil ,argssym)
                       (apply (car ,funs)
                              (apply-partially
                               (lambda (,funs ,global &rest ,argssym)
                                 (funcall ,runrestofhook ,funs ,global ,argssym))
                               (cdr ,funs) ,global)
                              ,argssym))
                   ;; Once there are no more functions on the hook, run
                   ;; the original body.
                   (apply (lambda ,args ,@body) ,argssym)))))
       (funcall ,runrestofhook ,hook
                ;; The global part of the hook, if any.
                ,(if (symbolp hook)
                     `(if (local-variable-p ',hook)
                          (default-value ',hook)))
                (list ,@args)))))
)

;;; emacs-subr-extras.el ends here

;; GNU subr.el buffer condition matching, kept available in standalone builds.
(unless (fboundp 'buffer-match-p)
  (defvar buffer-match-p--past-warnings nil)
(defun buffer-match-p (condition buffer-or-name &rest args)
  "Return non-nil if BUFFER-OR-NAME matches CONDITION.
CONDITION is either:
- the symbol t, to always match,
- the symbol nil, which never matches,
- a regular expression, to match a buffer name,
- a predicate function that takes BUFFER-OR-NAME plus ARGS as
  arguments, and returns non-nil if the buffer matches,
- a cons-cell, where the car describes how to interpret the cdr.
  The car can be one of the following:
  * `derived-mode': the buffer matches if the buffer's major mode
    is derived from the major mode in the cons-cell's cdr, or from any
    major mode in the list as accepted by `provided-mode-derived-p'.
  * `major-mode': the buffer matches if the buffer's major mode
    is eq to the cons-cell's cdr.  Prefer using `derived-mode'
    instead when both can work.
  * `category': when this function is called from `display-buffer',
    the buffer matches if the caller of `display-buffer' provides
    `(category . SYMBOL)' in its ACTION argument, and SYMBOL is `eq'
    to the cons-cell's cdr.
  * `this-command': the buffer matches if the command now being executed
    is `eq' to or a `memq' of the cons-cell's cdr.
    (This case is not useful when calling `buffer-match-p' directly, but
    is needed to support the `this-command' buffer display condition
    entry.  See Info node `(elisp)Choosing Window'.)
  * `not': the cadr is interpreted as a negation of a condition.
  * `and': the cdr is a list of recursive conditions, that all have
    to be met.
  * `or': the cdr is a list of recursive condition, of which at
    least one has to be met."
  (letrec
      ((buffer (get-buffer buffer-or-name))
       (match
        (lambda (conditions)
          (catch 'match
            (dolist (condition conditions)
              (when (pcase condition
                      ('t t)
                      ((pred stringp)
                       (string-match-p condition (buffer-name buffer)))
                      ((pred functionp)
                       (if (cdr args)
                           ;; New in Emacs>29.1. no need for compatibility hack.
                           (apply condition buffer-or-name args)
                         (condition-case-unless-debug err
                             (apply condition buffer-or-name args)
                           (wrong-number-of-arguments
                            (unless (member condition
                                            buffer-match-p--past-warnings)
                              (message "%s" (error-message-string err))
                              (push condition buffer-match-p--past-warnings))
                            (apply condition buffer-or-name
                                   (if args nil '(nil)))))))
                      (`(category . ,category)
                       (eq (alist-get 'category (cdar args)) category))
                      (`(this-command . ,command-or-commands)
                       (if (listp command-or-commands)
                           (memq this-command command-or-commands)
                         (eq this-command command-or-commands)))
                      (`(major-mode . ,mode)
                       (eq
                        (buffer-local-value 'major-mode buffer)
                        mode))
                      (`(derived-mode . ,mode)
                       (provided-mode-derived-p
                        (buffer-local-value 'major-mode buffer)
                        mode))
                      (`(not . ,cond)
                       (not (funcall match cond)))
                      (`(or . ,args)
                       (funcall match args))
                      (`(and . ,args)
                       (catch 'fail
                         (dolist (c args)
                           (unless (funcall match (list c))
                             (throw 'fail nil)))
                         t)))
                (throw 'match t)))))))
    (funcall match (list condition)))))

(unless (fboundp 'match-buffers)
(defun match-buffers (condition &optional buffers &rest args)
  "Return a list of buffers that match CONDITION, or nil if none match.
See `buffer-match-p' for various supported CONDITIONs.
By default all buffers are checked, but the optional
argument BUFFERS can restrict that: its value should be
an explicit list of buffers to check.
Optional arguments ARGS are passed to `buffer-match-p', for
predicate conditions in CONDITION."
  (let (bufs)
    (dolist (buf (or buffers (buffer-list)))
      (when (apply #'buffer-match-p condition (get-buffer buf) args)
        (push buf bufs)))
    bufs)))
(when (or (not (fboundp 'insert-into-buffer)) (fboundp 'nelisp--repr))
  (defun insert-into-buffer (&rest args)
  "Insert the contents of the current buffer into BUFFER.
If START/END, only insert that region from the current buffer.
Point in BUFFER will be placed after the inserted text."
  (unless (and (<= 1 (length args)) (<= (length args) 3))
    (signal 'wrong-number-of-arguments (list '(1 . 3) (length args))))
  (let ((buffer (nth 0 args)) (start (nth 1 args)) (end (nth 2 args))
        (current (current-buffer)))
    (with-current-buffer buffer
      (insert-buffer-substring current start end))))
)
(when (or (not (fboundp 'replace-string-in-region)) (fboundp 'nelisp--repr))
  (defun replace-string-in-region (&rest args)
    "Replace STRING with REPLACEMENT in the region from START to END.
The number of replaced occurrences are returned, or nil if STRING
is absent. Comparisons and replacements are case-sensitive."
    (unless (and (<= 2 (length args)) (<= (length args) 4))
      (signal 'wrong-number-of-arguments (list '(2 . 4) (length args))))
    (let ((string (nth 0 args)) (replacement (nth 1 args))
          (start (nth 2 args)) (end (nth 3 args)))
      (if start
          (when (< start (point-min))
            (error "Start before start of buffer"))
        (setq start (point)))
      (if end
          (when (> end (point-max))
            (error "End after end of buffer"))
        (setq end (point-max)))
      (save-excursion
        (goto-char start)
        (save-restriction
          (narrow-to-region start end)
          (let ((matches 0) (case-fold-search nil))
            (while (search-forward string nil t)
              (let ((old-match-data (match-data t)))
                (replace-match replacement t t)
                (set-match-data old-match-data))
              (setq matches (1+ matches)))
            (and (not (zerop matches)) matches)))))))
(when (or (not (fboundp 'insert-buffer-substring-as-yank)) (fboundp 'nelisp--repr))
  (defun insert-buffer-substring-as-yank (&rest args)
    "Insert before point a part of BUFFER, stripping some text properties.
BUFFER may be a buffer or a buffer name.
Arguments START and END specify the substring in BUFFER."
    (unless (and (<= 1 (length args)) (<= (length args) 3))
      (signal 'wrong-number-of-arguments (list '(1 . 3) (length args))))
    (let ((buffer (nth 0 args)) (start (nth 1 args)) (end (nth 2 args))
          (opoint (point)))
      (insert-buffer-substring buffer start end)
      (remove-yank-excluded-properties opoint (point)))))

(defun nelisp-emacs-subr-extras--customize-mark-as-set-preserve-match-data
    (original &rest args)
  "Preserve match data while marking a Customize variable as set."
  (save-match-data (apply original args)))

(with-eval-after-load 'custom
  (advice-add 'customize-mark-as-set :around
              #'nelisp-emacs-subr-extras--customize-mark-as-set-preserve-match-data))


(defun nelisp-emacs-subr-extras--checkdoc-comments-preserve-match-data
    (original &rest args)
  "Preserve match data while checking comments."
  (save-match-data (apply original args)))

(with-eval-after-load 'checkdoc
  (advice-add 'checkdoc-comments :around
              #'nelisp-emacs-subr-extras--checkdoc-comments-preserve-match-data)
  (advice-add 'checkdoc :around
              #'nelisp-emacs-subr-extras--checkdoc-comments-preserve-match-data)
  (advice-add 'checkdoc-continue :around
              #'nelisp-emacs-subr-extras--checkdoc-comments-preserve-match-data))

(defun nelisp-emacs-subr-extras--apropos-library-preserve-match-data
    (original &rest args)
  "Preserve match data while describing an apropos library."
  (save-match-data (apply original args)))

(with-eval-after-load 'apropos
  (advice-add 'apropos-library :around
              #'nelisp-emacs-subr-extras--apropos-library-preserve-match-data))

(dolist (entry
         '((display-fill-column-indicator
            "Non-nil means display the fill column indicator.
If you set this non-nil, make sure ‘display-fill-column-indicator-character’
is also non-nil.
See Info node ‘Displaying Boundaries’ for details."
            (nil))
           (display-fill-column-indicator-character
            "Character to draw the indicator when `display-fill-column-indicator' is non-nil.
A good candidate is U+2502, and an alternative is (ascii 124) if the
font of ‘fill-column-indicator’ face does not support Unicode characters.
See Info node ‘Displaying Boundaries’ for details."
            (nil))
           (display-fill-column-indicator-column
            "Column for indicator when `display-fill-column-indicator' is non-nil.
The default value is t which means that the indicator
will use the ‘fill-column’ variable.  If it is set to an integer the
indicator will be drawn in that column.
See Info node ‘Displaying Boundaries’ for details."
            (t))
           (global-display-fill-column-indicator-mode
            "Non-nil if Global Display-Fill-Column-Indicator mode is enabled.
See the ‘global-display-fill-column-indicator-mode’ command
for a description of this minor mode.
Setting this variable directly does not take effect;
either customize it (see the info node ‘Easy Customization’)
or call the function ‘global-display-fill-column-indicator-mode’."
            t)
           (global-display-fill-column-indicator-modes
            "Which major modes `display-fill-column-indicator-mode' is switched on in.
This variable can be either t (all major modes), nil (no major modes),
or a list of modes and (not modes) to switch use this minor mode or
not.  For instance

  (c-mode (not message-mode mail-mode) text-mode)

means "use this mode in all modes derived from ‘c-mode’, don’t use in
modes derived from ‘message-mode’ or ‘mail-mode’, but do use in other
modes derived from ‘text-mode’".  An element with value t means "use"
and nil means "don’t use".  There’s an implicit nil at the end of the list."
            noset)))
  (let ((symbol (car entry)))
    (put symbol 'variable-documentation (cadr entry))
    (when (cddr entry)
      (put symbol (if (memq (caddr entry) '(t noset))
                      'custom-autoload
                    'standard-value)
           (caddr entry)))))

(put 'warning-fill-column 'apropos-inhibit t)


(defun nelisp-emacs-subr-extras--delete-duplicate-lines-preserve-match-data
    (original &rest args)
  "Preserve match data while deleting duplicate lines."
  (save-match-data (apply original args)))

(with-eval-after-load 'sort
  (advice-add 'delete-duplicate-lines :around
              #'nelisp-emacs-subr-extras--delete-duplicate-lines-preserve-match-data))

(put 'emacs-edit-sort-lines-direct 'apropos-inhibit t)


(put 'tab-width 'variable-documentation
     "Distance between tab stops (for display of tab characters), in columns.
This controls the width of a TAB character on display.
The value should be a positive integer.
Note that this variable doesn’t necessarily affect the size of the
indentation step.  However, if the major mode’s indentation facility
inserts one or more TAB characters, this variable will affect the
indentation step as well, even if ‘indent-tabs-mode’ is non-nil.")
(put 'tab-width 'standard-value '(8))

(defun nelisp-emacs-subr-extras--substitute-command-keys-match-data
    (original &rest args)
  "Match GNU match data after command key substitution."
  (let ((result (apply original args)))
    (set-match-data '(0 0))
    result))

;; Not advice: GNU's primitive keeps its own arglist and arity errors.
(defvar nelisp-emacs-subr-extras--substitute-command-keys-original nil)
(defvar nelisp-emacs-subr-extras--substitute-command-keys-wrapper nil)
;; Install again when a later definition has replaced the wrapper.
(when (and (fboundp 'substitute-command-keys)
           (not (eq (symbol-function 'substitute-command-keys)
                    nelisp-emacs-subr-extras--substitute-command-keys-wrapper)))
  (let ((original (symbol-function 'substitute-command-keys)))
    (setq nelisp-emacs-subr-extras--substitute-command-keys-original original
          nelisp-emacs-subr-extras--substitute-command-keys-wrapper
          (lambda (string &optional no-face include-menus)
            (nelisp-emacs-subr-extras--substitute-command-keys-match-data
             original string no-face include-menus))))
  (fset 'substitute-command-keys
        nelisp-emacs-subr-extras--substitute-command-keys-wrapper))

(defun nelisp-emacs-subr-extras--authinfo-mode-match-data
    (original &rest args)
  "Preserve GNU match data while starting Authinfo mode."
  (save-match-data (apply original args)))

(with-eval-after-load 'auth-source
  (advice-add 'authinfo-mode :around
              #'nelisp-emacs-subr-extras--authinfo-mode-match-data))



;;; emacs-subr-extras.el ends here
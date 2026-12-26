;;; emacs-syntax-table.el --- Minimal syntax-table for font-lock pre-pass  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Track R (2026-05-04) — minimum-viable syntax-table that the
;; font-lock pre-pass uses to identify *string* and *comment* regions.
;;
;; A "syntax table" here is just a hash from char → class symbol.
;; The class set is intentionally narrow (= what the pre-pass
;; needs):
;;
;;   word           default; alphanumeric / symbol-constituent
;;   open / close   ( )
;;   string-fence   "
;;   escape         \   (only meaningful inside a string)
;;   comment-start  ;   (line comment, single char)
;;   comment-end    \n  (line comment terminator)
;;   whitespace     space, tab
;;
;; The complete upstream Emacs syntax-table grammar (= 16+ classes,
;; flag bits, paired comment delimiters, syntactic-keyword
;; overlays) is OUT of scope for Track R.  When a major-mode needs
;; a different per-class char, it builds a fresh hash and binds
;; `font-lock-syntax-table' (or analogous).
;;
;; The integration point for font-lock is
;; `emacs-syntax-apply-faces-region' which walks a region and
;; faces every string + comment range with `font-lock-string-face'
;; / `font-lock-comment-face' respectively.  Run this AFTER the
;; keyword pass so syntactic faces win over keyword fontification
;; in string / comment text.

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- syntax tables and parse-partial-sexp work on ec-buffers.
;;; Code:

(require 'emacs-buffer)
(require 'emacs-faces)
(require 'emacs-char-table)

;;;; --- standard table --------------------------------------------------------

(defvar emacs-syntax--standard-table
  (let ((tbl (make-hash-table :test 'eql)))
    (puthash ?\" 'string-fence tbl)
    (puthash ?\\ 'escape       tbl)
    (puthash ?\; 'comment-start tbl)
    (puthash ?\n 'comment-end  tbl)
    (puthash ?\( 'open         tbl)
    (puthash ?\) 'close        tbl)
    (puthash ?\s 'whitespace   tbl)
    (puthash ?\t 'whitespace   tbl)
    tbl)
  "Default syntax table used when no major-mode override is set.
A hash-table mapping integer CHAR → class symbol.  Chars not
present default to `word'.")

(defun emacs-syntax-class-of (char &optional table)
  "Return the syntax class symbol for CHAR in TABLE.
TABLE defaults to `emacs-syntax--standard-table'.  Chars not in
the table default to `word'."
  (or (gethash char (or table emacs-syntax--standard-table))
      'word))

(defun emacs-syntax-modify-entry (char class &optional table)
  "Set CHAR's syntax class to CLASS in TABLE (default = standard).
Returns CLASS.  If CLASS is nil, the entry is removed (= falls
back to `word')."
  (let ((tbl (or table emacs-syntax--standard-table)))
    (if class
        (puthash char class tbl)
      (remhash char tbl))
    class))

;;;; --- font-lock pre-pass ----------------------------------------------------

(defun emacs-syntax--char-at (buf pos)
  "Return the char at 1-based POS in BUF, or nil if out-of-range.
Implemented via `nelisp-ec-buffer-substring' which is the available
single-char accessor on the substrate (= no `char-after' yet)."
  (when (and (fboundp 'nelisp-ec-buffer-substring) buf)
    (let* ((nelisp-ec--current-buffer buf)
           (s (condition-case _
                  (nelisp-ec-buffer-substring pos (1+ pos))
                (error nil))))
      (and (stringp s) (> (length s) 0) (aref s 0)))))

(defun emacs-syntax-apply-faces-region (start end &optional buf table)
  "Walk BUF in [START, END) and face strings + line-comments.

Strings get `font-lock-string-face'; line comments get
`font-lock-comment-face'.  Use this AFTER the keyword pass so
syntactic faces overwrite any keyword face that fired inside a
string / comment.  No-op when neither buffer nor required
substrate is available (= host-driver fixture mode)."
  (when (and (fboundp 'nelisp-ec-buffer-substring)
             (fboundp 'emacs-buffer-put-text-property))
    (let* ((tbl (or table emacs-syntax--standard-table))
           (state 'code)
           (range-start nil)
           (escape nil)
           ;; Snapshot the region in one substrate call instead of
           ;; per-char (= O(n) substrate hops dropped to O(1)).
           (region (let ((nelisp-ec--current-buffer
                          (or buf (and (boundp 'nelisp-ec--current-buffer)
                                       nelisp-ec--current-buffer))))
                     (condition-case _
                         (nelisp-ec-buffer-substring start end)
                       (error nil))))
           (rlen (and region (length region)))
           (i 0))
      (while (and rlen (< i rlen))
        (let* ((ch (aref region i))
               (cls (emacs-syntax-class-of ch tbl))
               (abs-pos (+ start i)))
          (cond
           ;; In code: maybe enter string / comment.
           ((eq state 'code)
            (cond
             ((eq cls 'string-fence)
              (setq state 'string range-start abs-pos escape nil))
             ((eq cls 'comment-start)
              (setq state 'comment range-start abs-pos))))
           ;; In string: handle escape + closing fence.
           ((eq state 'string)
            (cond
             (escape (setq escape nil))
             ((eq cls 'escape) (setq escape t))
             ((eq cls 'string-fence)
              (emacs-buffer-put-text-property
               range-start (1+ abs-pos) 'face 'font-lock-string-face buf)
              (setq state 'code range-start nil))))
           ;; In comment: end-of-line closes it.
           ((eq state 'comment)
            (when (eq cls 'comment-end)
              (emacs-buffer-put-text-property
               range-start (1+ abs-pos) 'face 'font-lock-comment-face buf)
              (setq state 'code range-start nil)))))
        (setq i (1+ i)))
      ;; Unterminated open at end-of-region: face to end.
      (when range-start
        (emacs-buffer-put-text-property
         range-start end 'face
         (if (eq state 'string) 'font-lock-string-face
           'font-lock-comment-face)
         buf))
      nil)))

(defun emacs-syntax-state-at (pos &optional buf table)
  "Walk BUF from BOB to POS, returning the current syntactic state.
One of `code', `string', `comment'.  Used by syntactic-aware
matchers (= e.g. a keyword that should only fire in code)."
  (let* ((tbl (or table emacs-syntax--standard-table))
         (state 'code)
         (escape nil)
         (region (let ((nelisp-ec--current-buffer
                        (or buf (and (boundp 'nelisp-ec--current-buffer)
                                     nelisp-ec--current-buffer))))
                   (condition-case _
                       (nelisp-ec-buffer-substring 1 pos)
                     (error nil))))
         (rlen (and region (length region)))
         (i 0))
    (while (and rlen (< i rlen))
      (let* ((ch (aref region i))
             (cls (emacs-syntax-class-of ch tbl)))
        (cond
         ((eq state 'comment)
          (when (eq cls 'comment-end) (setq state 'code)))
         ((eq state 'string)
          (cond
           (escape (setq escape nil))
           ((eq cls 'escape) (setq escape t))
           ((eq cls 'string-fence) (setq state 'code))))
         (t
          (cond
           ((eq cls 'string-fence) (setq state 'string escape nil))
           ((eq cls 'comment-start) (setq state 'comment))))))
      (setq i (1+ i)))
    state))

;;;; --- upstream-compatible syntax-table layer --------------------------------

;; A second, upstream-faithful syntax-table API built on the real
;; `emacs-char-table' substrate, providing `char-syntax' /
;; `make-syntax-table' / `standard-syntax-table' / `modify-syntax-entry' /
;; `string-to-syntax' (Doc 06 MISSING ranks; `char-syntax' was a nil stub).
;; Entries are upstream raw descriptors (CLASS-CODE . MATCH); `char-syntax'
;; returns the class designator character.  This coexists with the narrow
;; hash-based Track R helpers above (different `emacs-syntax-table-' prefix).
;;
;; The current table is a dynamic value (default standard).  Full buffer-local
;; syntax tables are stored in the substrate's buffer-local variables.

(defconst emacs-syntax-table--code-spec " .w_()'\"$\\/<>@!|"
  "Syntax class designator characters indexed by Emacs syntax class code.")

(defvar emacs-syntax-table--standard-char-table nil
  "Cached standard syntax char-table (built lazily).")

(defvar emacs-syntax-table--current nil
  "Dynamic current syntax char-table; nil means use the standard table.")

(defun emacs-syntax-table--standalone-p ()
  "Return non-nil under standalone NeLisp.
The NeLisp reader binds `emacs-version' just like host Emacs, so a bare
`(not (boundp 'emacs-version))' test misfires there.  Detect the
standalone path by a NeLisp-only primitive (`nl-write-file'), matching
the standalone predicate in `emacs-char-table.el'."
  (or (fboundp 'nl-write-file)
      (not (boundp 'emacs-version))))

(defun emacs-syntax-table--install-function-p (symbol)
  "Return non-nil when SYMBOL's unprefixed shim should be installed.
Always installs under standalone NeLisp — overriding both the
`emacs-stub-bulk.el' nil-stubs and the (also-standalone) plain-list/
plain-vector `emacs-stub.el' / `emacs-stub-bulk.el' syntax-table
fallbacks, which load earlier in the bootstrap bundle and would
otherwise stay `fboundp' and shadow this module's real char-table-backed
implementations for the rest of the session (Doc 51 defect: callers of
e.g. `(make-syntax-table)' got back the stub's `(syntax-table nil)'
list, and any later `aref' on it signalled `wrong-type-argument
arrayp').  Under host Emacs, only installs when SYMBOL is not already
bound (host C builtin wins)."
  (if (emacs-syntax-table--standalone-p)
      t
    (not (fboundp symbol))))

(defun emacs-syntax-table--build-standard ()
  "Build a fresh standard syntax char-table matching Emacs ASCII classes.
Non-ASCII defaults to word; ASCII classes are baked from the host standard
syntax table."
  (let ((tbl (emacs-char-table-make 'syntax-table (cons 2 nil))))
    (dolist (c '(9 10 12 13 32))
      (emacs-char-table-set tbl c (cons 0 nil)))
    (dolist (c '(0 1 2 3 4 5 6 7 8 11 14 15 16 17 18 19 20 21 22 23 24 25 26 27
                 28 29 30 31 33 35 39 44 46 58 59 63 64 94 96 126 127))
      (emacs-char-table-set tbl c (cons 1 nil)))
    (dolist (c '(38 42 43 45 47 60 61 62 95 124))
      (emacs-char-table-set tbl c (cons 3 nil)))
    (emacs-char-table-set tbl 34 (cons 7 nil))
    (emacs-char-table-set tbl 92 (cons 9 nil))
    ;; GNU's standard table makes NO-BREAK SPACE whitespace.
    (emacs-char-table-set tbl #xa0 (cons 0 nil))
    (emacs-char-table-set tbl 40 (cons 4 41))
    (emacs-char-table-set tbl 41 (cons 5 40))
    (emacs-char-table-set tbl 91 (cons 4 93))
    (emacs-char-table-set tbl 93 (cons 5 91))
    (emacs-char-table-set tbl 123 (cons 4 125))
    (emacs-char-table-set tbl 125 (cons 5 123))
    tbl))

(defun emacs-syntax-table-standard ()
  "Return the cached standard syntax char-table, building it on first use."
  (or emacs-syntax-table--standard-char-table
      (setq emacs-syntax-table--standard-char-table
            (emacs-syntax-table--build-standard))))

(defconst emacs-syntax-table--local-key 'emacs-syntax-table--buffer-local
  "Buffer-local variable key holding a buffer's syntax char-table.")

(defun emacs-syntax-table--buffer ()
  "Return the coherent current buffer owner, or nil.
Standalone may retain native buffers while library buffer state supplies
its local-variable sidecar.  Do not turn their syntax tables into globals."
  (if (and (fboundp 'nelisp--repr) (fboundp 'current-buffer))
      (current-buffer)
    (and (boundp 'nelisp-ec--current-buffer) nelisp-ec--current-buffer)))

(defun emacs-syntax-table-current ()
  "Return the active syntax char-table.
Precedence: a global `emacs-syntax-table--current' (only set when there is no
buffer to own the table), then the current buffer's buffer-local table, then the
standard table.  `with-syntax-table' no longer binds the global: it sets and
restores the current buffer's table, as GNU does."
  (or emacs-syntax-table--current
      (if (fboundp 'nelisp--repr)
          ;; Standalone swap engine: the current buffer's live buffer-local
          ;; value sits in the variable's global cell, so an unbound cell means
          ;; no local table and a bound one is the current buffer's own table.
          (and (boundp emacs-syntax-table--local-key)
               (symbol-value emacs-syntax-table--local-key))
        (let ((buf (emacs-syntax-table--buffer)))
          (and buf
               (fboundp 'emacs-buffer-local-variable-p)
               (emacs-buffer-local-variable-p emacs-syntax-table--local-key buf)
               (emacs-buffer-buffer-local-value emacs-syntax-table--local-key buf))))
      (emacs-syntax-table-standard)))

(defun emacs-syntax-table--set-library-table (table)
  "Store TABLE when the standalone buffer-local swap engine is absent."
  (let ((buf (emacs-syntax-table--buffer)))
    (if (and buf (fboundp 'emacs-buffer-set-buffer-local-value))
        (emacs-buffer-set-buffer-local-value emacs-syntax-table--local-key buf table)
      (setq emacs-syntax-table--current table))))

(defun emacs-syntax-table-set-current (table)
  "Make TABLE the syntax char-table of the current buffer (buffer-local).
Normalize bootstrap records to their shared sparse view so array access
uses the native bridge.  Falls back to a global setting without a buffer."
  (setq table (emacs-char-table--storage table))
  (if (fboundp 'nelisp--repr)
      ;; The swap engine saves and restores this local across buffer switches,
      ;; so the variable cell alone is the per-buffer store (no sidecar write).
      ;; Bound means the current buffer already has its local (see
      ;; `emacs-syntax-table-current'); `make-local-variable' costs ~6 us.
      (if (boundp emacs-syntax-table--local-key)
          (set emacs-syntax-table--local-key table)
        (set (make-local-variable emacs-syntax-table--local-key) table))
    (emacs-syntax-table--set-library-table table))
  table)

(defun emacs-syntax-table-make (&optional parent)
  "Return a fresh syntax char-table inheriting from PARENT (default standard)."
  (let ((tbl (emacs-char-table-make 'syntax-table nil)))
    (emacs-char-table-set-parent tbl (or parent (emacs-syntax-table-standard)))
    tbl))

(defconst emacs-syntax-table--designator-codes
  (let ((codes (make-vector 128 nil)))
    (dotimes (i (length emacs-syntax-table--code-spec))
      (aset codes (aref emacs-syntax-table--code-spec i) i))
    (aset codes ?- 0)
    codes)
  "Syntax class codes indexed by ASCII designator.")

(defconst emacs-syntax-table--simple-descriptors
  (let ((entries (make-vector 16 nil)))
    (dotimes (code 16)
      (unless (= code 13)
        (aset entries code (cons code nil))))
    entries)
  "Shared descriptors for classes without matching characters or flags.")

(defun emacs-syntax-table--designator-code (designator)
  "Return the syntax class code for DESIGNATOR, signaling invalid letters."
  (or (and (< designator 128) (aref emacs-syntax-table--designator-codes designator))
      (error "Invalid syntax description letter: %c" designator)))

(defun emacs-syntax-table-string-to-syntax (descriptor)
  "Parse DESCRIPTOR's class, matching character and syntax flags."
  (unless (stringp descriptor)
    (signal 'wrong-type-argument (list 'stringp descriptor)))
  (let* ((nchars (length descriptor))
         (code (emacs-syntax-table--designator-code
                (if (> nchars 0) (aref descriptor 0) 0))))
    (if (= nchars 1)
        (aref emacs-syntax-table--simple-descriptors code)
      (let ((match (and (> nchars 1) (aref descriptor 1)))
            (i 2))
        (when (eq match ?\s) (setq match nil))
        (while (< i nchars)
          (let ((flag (cdr (assq (aref descriptor i)
                                '((?1 . 65536) (?2 . 131072) (?3 . 262144)
                                  (?4 . 524288) (?p . 1048576) (?b . 2097152)
                                  (?n . 4194304) (?c . 8388608))))))
            (when flag (setq code (logior code flag))))
          (setq i (1+ i)))
        ;; Inherit syntax is represented by a nil entry.
        (cond ((= (logand code 255) 13) nil)
              ((and (null match) (< code 16))
               (aref emacs-syntax-table--simple-descriptors code))
              (t (cons code match)))))))

(defun emacs-syntax-table--check-character (char)
  "Signal a character type error for an invalid CHAR."
  (unless (and (integerp char) (<= 0 char) (<= char #x3fffff))
    (signal 'wrong-type-argument (list 'characterp char))))

(defvar emacs-syntax-table--checked nil
  "The last two tables `emacs-syntax-table--check-table' accepted.
A char-table's subtype never changes, so a table seen here needs no check;
two entries cover the alternation of `with-syntax-table'.")

(defun emacs-syntax-table--check-table (table)
  "Require a char-table with syntax-table subtype."
  (unless (or (eq table (car emacs-syntax-table--checked))
              (eq table (cdr emacs-syntax-table--checked)))
    (unless (and (emacs-char-table-p table)
                 (eq (emacs-char-table-subtype table) 'syntax-table))
      (signal 'wrong-type-argument (list 'syntax-table-p table)))
    (setq emacs-syntax-table--checked
          (cons table (car emacs-syntax-table--checked)))))

(defun emacs-syntax-table-modify-entry (char descriptor &optional table)
  "Set CHAR or its inclusive range to DESCRIPTOR in TABLE; return nil."
  (if (consp char)
      (progn (emacs-syntax-table--check-character (car char))
             (emacs-syntax-table--check-character (cdr char)))
    (emacs-syntax-table--check-character char))
  (let ((tbl (or table (emacs-syntax-table-current))))
    (emacs-syntax-table--check-table tbl)
    ;; Keep large ranges sparse and ignore reversed ranges, as Emacs does.
    (emacs-char-table-set-range
     tbl char (emacs-syntax-table-string-to-syntax descriptor))
    nil))

(defun emacs-syntax-table-char-syntax (char &optional table)
  "Return CHAR's syntax class designator via TABLE (default current).
Like GNU `char-syntax' this ignores `syntax-table' text properties."
  (unless (and (integerp char) (<= 0 char) (<= char #x3fffff))
    (emacs-syntax-table--check-character char))
  (let* ((tbl (or table
                  ;; Same result as `emacs-syntax-table-current' with the
                  ;; standalone no-buffer-local-table shortcut inlined.
                  emacs-syntax-table--current
                  (if (and (fboundp 'nelisp--repr)
                           (not (boundp emacs-syntax-table--local-key)))
                      (or emacs-syntax-table--standard-char-table
                          (emacs-syntax-table-standard))
                    (emacs-syntax-table-current))))
         ;; The active table and the cached standard table are known
         ;; syntax char-tables.  Casing passes its table explicitly on
         ;; every character, so recognize the standard table by identity.
         ;; Other explicit tables use the shape-checked library lookup.
         (entry (if (and (< char 128) emacs-char-table--fast-aref-p
                         (or (null table)
                             (eq table emacs-syntax-table--standard-char-table)))
                    (aref tbl char)
                  (emacs-char-table-ref tbl char)))
         (code (cond ((consp entry) (car entry))
                     ((integerp entry) entry)
                     ;; GNU SYNTAX: a non-cons entry is whitespace.
                     (t 0))))
    (aref emacs-syntax-table--code-spec (logand code 255))))

(declare-function nelisp-buffer-p "nelisp-stdlib-prelude" (object))
(declare-function nelisp-buffer-tcache "nelisp-stdlib-prelude" (buffer))
(declare-function nelisp-buffer-tick "nelisp-stdlib-prelude" (buffer))
(declare-function nelisp-buffer-string "nelisp-stdlib-prelude" (&optional buffer))
(declare-function nelisp-buffer-store "nelisp-stdlib-prelude" (buffer))
(declare-function nelisp-buffer-len "nelisp-stdlib-prelude" (buffer))
(declare-function nelisp-buffer-zbyte "nelisp-stdlib-prelude" (buffer))
(declare-function nelisp-buffer-blen "nelisp-stdlib-prelude" (buffer))
(declare-function nelisp-buffer-substring "nelisp-stdlib-prelude" (start end &optional buffer))
(declare-function nelisp--char-table-epoch "nelisp-stdlib-prelude" ())
(declare-function nelisp-syntax-table-properties-p
                  "nelisp-stdlib-prelude" (&optional include-overlays from to))
(declare-function nelisp--syntax-pending-propertize "nelisp-stdlib-prelude" ())
(declare-function nelisp--syntax-ready-before "nelisp-stdlib-prelude" (pos))
(declare-function nelisp--syntax-skip-forward "nelisp-stdlib-prelude"
                  (scan syntax limit))
(declare-function nelisp--syntax-propertize-at "nelisp-stdlib-prelude" (pos &optional end))
(defvar nelisp--syntax-propertize-limit)
(defvar nelisp--chartab-lisp-epoch)

(defvar emacs-syntax-table--parse-ascii-cache nil
  "Last [TABLE EPOCH CODES] used by the partial parser.")

(defun emacs-syntax-table--parse-ascii-codes (table)
  "Return the raw syntax codes the partial parser keeps for TABLE.
Slots 0 to 127 hold the ASCII characters.  Slots 128 to 383 hold the
non-ASCII characters seen so far, at 128 plus the low byte, and slots 384
to 639 their codes; `emacs-syntax-table--parse-code' fills them.  All are
valid for one table and one char-table epoch."
  (let ((epoch (and (fboundp 'nelisp--char-table-epoch)
                    (+ nelisp--chartab-lisp-epoch (nelisp--char-table-epoch))))
        (cached emacs-syntax-table--parse-ascii-cache))
    (if (and epoch cached (eq (aref cached 0) table)
             (= (aref cached 1) epoch))
        (aref cached 2)
      (let* ((values (emacs-char-table-ascii-values table))
             (codes (make-vector 640 nil)))
        (dotimes (ch 128)
          (let ((entry (if values (aref values ch)
                         (emacs-char-table-ref table ch))))
            (aset codes ch (if (consp entry) (car entry) 2))))
        (when epoch
          (setq emacs-syntax-table--parse-ascii-cache (vector table epoch codes)))
        codes))))

(defun emacs-syntax-table--parse-code (table ascii ch property)
  "Return the syntax code of CH, with optional PROPERTY overriding TABLE."
  (cond
   ((and (consp property) (integerp (car property))
         (< (logand (car property) 255) 16))
    (car property))
   ((and property (emacs-char-table-p property))
    (let ((entry (emacs-char-table-ref property ch)))
      (if (consp entry) (car entry) 2)))
   ((< ch 128) (aref ascii ch))
   (t (let ((slot (+ 128 (logand ch 255))))
        (if (eq (aref ascii slot) ch)
            (aref ascii (+ slot 256))
          (let* ((entry (emacs-char-table-ref table ch))
                 (code (if (consp entry) (car entry) 2)))
            (aset ascii slot ch)
            (aset ascii (+ slot 256) code)
            code))))))

(defsubst emacs-syntax-table--parse-comment-style (primary secondary)
  "Return the comment style for PRIMARY and SECONDARY syntax flags."
  (let ((style (logior (logand (lsh primary -21) 1)
                       (logand (lsh (logior primary secondary) -22) 2))))
    (unless (= style 0) style)))

;; SCAN is the continuation carried across syntax-property boundaries.
;; In order: index, depth, minimum depth, open parens, string, comment, style,
;; after-quote, last sexp, last start, literal start, token start, pending
;; syntax and stop position (nil while scanning).
(defun emacs-syntax-table--parse-comment-action
    (raw code pending start-pair incomment style)
  "Return the syntax transition for a significant character inside a comment."
  (if (and (eq incomment t) (null style) (or (eq raw 11) (eq raw 12)))
      ;; Unflagged delimiters in a style-a comment cannot form a pair.
      (and (eq raw 12) 'end)
    (let* ((end-pair (and pending (/= (logand pending 262144) 0)
                          (/= (logand raw 524288) 0)))
           (pair-nested (and (or start-pair end-pair)
                             (/= (logand (logior raw pending) 4194304) 0)))
           (nested (integerp incomment)))
      (cond
       ((or (and (eq style 'syntax-table) (= code 14))
            (and end-pair (eq pair-nested nested)
                 (eq (emacs-syntax-table--parse-comment-style pending raw) style))
            (and (= code 12)
                 (eq (/= (logand raw 4194304) 0) nested)
                 (eq (emacs-syntax-table--parse-comment-style raw 0) style)))
        'end)
       ((and nested
             (or (and start-pair pair-nested
                      (eq (emacs-syntax-table--parse-comment-style raw pending) style))
                 (and (= code 11) (/= (logand raw 4194304) 0)
                      (eq (emacs-syntax-table--parse-comment-style raw 0) style))))
        'nested)
       ((memq code '(9 10)) 'escape)
       ((or (/= (logand raw 262144) 0)
            (and nested (/= (logand raw 65536) 0)))
        'pending)))))

;; Native buffer subjects use the existing `nelisp--gb-char' reader.
;; nl_gb_at reads the two sides of the gap; nl_gb_c2b carries the last
;; character/byte pair forward or backward instead of searching a snapshot's
;; multibyte string checkpoints.  Keep the buffer object rooted, not a raw
;; store pointer, across allocation and syntax propertization.
(declare-function nelisp--gb-char "nelisp-stdlib-prelude" (buffer index))
(declare-function nelisp--gb-find-nonascii "ext:nelisp-runtime" (buffer pos lim))

(defmacro emacs-syntax-table--ascii-word-run (region ascii next limit character code)
  "Advance NEXT in place, reusing the bound CHARACTER and CODE slots."
  `(progn
     (while (and (< ,next ,limit)
                 (progn (setq ,character (aref ,region ,next)) (< ,character 128))
                 (progn (setq ,code (aref ,ascii ,character))
                        (or (eq ,code 2) (eq ,code 3) (eq ,code 6))))
       (setq ,next (1+ ,next)))
     ,next))

(defun emacs-syntax-table--parse-ascii-run
    (region ascii next limit literal &optional buffer-subject)
  "Return the end of the plain ASCII run starting at NEXT.
BUFFER-SUBJECT selects the native buffer reader; otherwise REGION is a string."
  (let (ch code)
    (if buffer-subject
        (if literal
            (while (and (< next limit)
                        (progn (setq ch (nelisp--gb-char region next)) (< ch 128))
                        (< (aref ascii ch) 7))
              (setq next (1+ next)))
          (while (and (< next limit)
                      (progn (setq ch (nelisp--gb-char region next)) (< ch 128))
                      (progn (setq code (aref ascii ch))
                             (or (eq code 2) (eq code 3) (eq code 6))))
            (setq next (1+ next))))
      (if literal
          (while (and (< next limit)
                      (progn (setq ch (aref region next)) (< ch 128))
                      (< (aref ascii ch) 7))
            (setq next (1+ next)))
        (emacs-syntax-table--ascii-word-run region ascii next limit ch code))))
  next)

(defmacro emacs-syntax-table--parse-subject-inline (buffer position limit)
  "Return [SUBJECT ORIGIN END], reusing only an already current text memo.
SUBJECT is read at indexes of a position minus ORIGIN, below END only.
It is the text store while the text from POSITION is ASCII, else BUFFER.
Large subjects retain direct reads. Never copy text on an edit tick."
  ;; nelisp-buffer slots: store 2, tick 11, gap character 13, length 14,
  ;; text memo 15, gap byte 17, total bytes 18, cached byte position 20.
  (let ((b (make-symbol "subject-buffer"))
        (p (make-symbol "subject-position"))
        (hi (make-symbol "subject-limit"))
        (snapshot (make-symbol "subject-snapshot")))
    `(let* ((,b ,buffer) (,p ,position) (,hi ,limit)
            (,snapshot (let ((memo (and (<= (aref ,b 14) 32768)
                                        (aref ,b 15))))
                         (and memo (= (car memo) (aref ,b 11))
                              (cdr memo)))))
       (cond
        (,snapshot (vector ,snapshot 1 ,hi))
        ((= (aref ,b 14) (aref ,b 18))
         (let* ((store (aref ,b 2))
                (gap (1+ (aref ,b 13)))
                (size (- (length store) (aref ,b 18)))
                (before (< ,p gap)))
           (vector store (if before 1 (- 1 size))
                   (if before (min ,hi gap) ,hi))))
        (t
         ;; Some character is above ASCII.  The store still serves a long
         ;; ASCII run; a short one is read through the buffer, a few hundred
         ;; characters at a time so that dense text is not searched at each.
         (let* ((gap (1+ (aref ,b 13)))
                (before (< ,p gap))
                (top (if (and before (< gap ,hi)) gap ,hi))
                (end (1+ (nelisp--gb-find-nonascii ,b (1- ,p) (1- top)))))
           (if (and (< end top) (< end (+ ,p 64)))
               (vector ,b 1 (min ,hi (+ ,p 512)))
             (let ((store (aref ,b 2))
                   (origin (- ,p (aref ,b 20))))
               (vector store
                       (if before origin
                         (- origin (- (length store) (aref ,b 18))))
                       end)))))))))

(defun emacs-syntax-table--parse-subject (buffer position limit)
  "Callable live segment view, also used by a bootstrap reader's older rows."
  (emacs-syntax-table--parse-subject-inline buffer position limit))

(defun emacs-syntax-table--parse-interval
    (region ascii tbl syntax-property offset end n scan
     comment-escape targetdepth stopbefore commentstop)
  "Scan REGION through END in the current syntax interval, updating SCAN."
  ;; Bind the loop variables before the first aref call.  This keeps
  ;; them in lexical slots across backedges in the native compiler.
  (let (i depth mindepth open instr incomment scan-style afterq last-sexp
        last-start scstart tok-start quoted-syntax done
        ch abs raw code pending start-pair buffer-text)
    (setq buffer-text (not (stringp region))
          i (aref scan 0)
          depth (aref scan 1)
          mindepth (aref scan 2)
          open (aref scan 3)
          instr (aref scan 4)
          incomment (aref scan 5)
          scan-style (aref scan 6)
          afterq (aref scan 7)
          last-sexp (aref scan 8)
          last-start (aref scan 9)
          scstart (aref scan 10)
          tok-start (aref scan 11)
          quoted-syntax (aref scan 12)
          done (aref scan 13))
    (while (and (< i end) (not done))
      (setq abs (+ offset i))
      (setq ch (if buffer-text (nelisp--gb-char region i) (aref region i))
            raw (if (and (null syntax-property) (< ch 128))
                    (aref ascii ch)
                  ;; Pass the plain non-ASCII characters that follow a plain
                  ;; one: like those of an ASCII run they change no state.
                  ;; `emacs-syntax-table--parse-ascii-run' cannot do this: each
                  ;; temporary there costs every call, also for ASCII text.
                  (when (and buffer-text (null syntax-property)
                             (not (or quoted-syntax afterq stopbefore)))
                    (setq code (emacs-syntax-table--parse-code tbl ascii ch nil))
                    (let ((literal (or instr incomment)) next slot)
                      (while (and (if literal (< code 7)
                                    (or (= code 2) (= code 3)))
                                  (< (1+ i) end)
                                  (>= (setq next (nelisp--gb-char region (1+ i)))
                                      128)
                                  (progn (setq slot (+ 128 (logand next 255)))
                                         (eq (aref ascii slot) next))
                                  (progn (setq code (aref ascii (+ slot 256)))
                                         (if literal (< code 7)
                                           (or (= code 2) (= code 3)))))
                        (setq i (1+ i)))))
                  (emacs-syntax-table--parse-code tbl ascii ch syntax-property))
            code (logand raw 255)
            pending quoted-syntax
            quoted-syntax nil
            start-pair (and pending (/= (logand pending 65536) 0)
                            (/= (logand raw 131072) 0)))
      (cond
       ((and afterq (or (not incomment) comment-escape))
        (setq afterq nil quoted-syntax nil)
        (unless (or instr incomment tok-start) (setq tok-start abs)))
       ((and (null syntax-property) (or instr incomment) (< raw 7))
        ;; ASCII characters in these classes cannot end the current
        ;; string or comment, and cannot start an escape or comment pair.
        (setq afterq nil)
        (setq i (1- (emacs-syntax-table--parse-ascii-run
                     region ascii (1+ i) end t buffer-text))))
       (instr
        (cond
         ((memq code '(9 10)) (setq afterq t quoted-syntax raw))
         ((if (eq instr t) (= code 15) (and (= code 7) (eq ch instr)))
          (setq instr nil scstart nil last-sexp last-start)
          (when (eq commentstop 'syntax-table)
            (setq done (1+ abs))))))
       (incomment
        (setq afterq nil)
        (let ((action (emacs-syntax-table--parse-comment-action
                       raw code pending start-pair incomment scan-style)))
          (cond
           ((eq action 'end)
            (if (and (integerp incomment) (> incomment 1))
                (setq incomment (1- incomment))
              (setq incomment nil scstart nil scan-style nil raw 0)
              (when (eq commentstop 'syntax-table)
                (setq done (1+ abs)))))
           ((eq action 'nested) (setq incomment (1+ incomment)))
           ((eq action 'escape)
            ;; A trailing escape remains visible in the continuation.
            (when (or comment-escape (= (1+ i) n))
              (setq afterq t quoted-syntax raw)))
           ((eq action 'pending) (setq quoted-syntax raw)))))
       (start-pair
        ;; syntax.c scan_sexps_forward looks ahead from a comment-start
        ;; first character, so an open paren that begins "{-" never
        ;; opened a list; undo the depth this scan gave it.
        (when (and (= (logand pending 255) 4) open (= (car open) (1- abs)))
          (setq depth (1- depth) open (cdr open)))
        ;; Either character's `n' flag makes the comment nestable.
        (setq tok-start nil scstart (1- abs)
              scan-style (emacs-syntax-table--parse-comment-style raw pending)
              incomment (if (= (logand (logior raw pending) 4194304) 0) t 1))
        (when commentstop (setq done (1+ abs))))
       ((and (>= raw 1048576)
             (/= (logand raw 1048576) 0)
             (not (and tok-start (memq code '(2 3 6 9 10)))))
        (when (integerp tok-start)
          (setq last-sexp tok-start last-start tok-start))
        (setq tok-start nil))
       ((and stopbefore
             (or (memq code '(4 7 15))
                 (and (not tok-start) (memq code '(2 3 9 10)))))
        (setq done abs quoted-syntax pending))
       (t
        (cond
         ((or (= code 2) (= code 3))
          (unless tok-start (setq tok-start abs))
          (when (and (null syntax-property) (< raw 16))
            (if buffer-text
                (setq i (1- (emacs-syntax-table--parse-ascii-run
                             region ascii (1+ i) end nil t)))
              ;; CH and CODE are dead after this clause; the next iteration
              ;; reloads them. Reuse their slots instead of binding run temps.
              (progn
                (setq i (1+ i))
                (emacs-syntax-table--ascii-word-run region ascii i end ch code)
                (setq i (1- i))))))
         ((or (= code 4) (= code 5))
          (if (= code 4)
              (setq depth (1+ depth) open (cons abs open)
                    last-sexp nil last-start nil tok-start nil)
            (when (integerp tok-start) (setq last-start tok-start))
            (setq tok-start nil depth (1- depth))
            (when (< depth mindepth) (setq mindepth depth))
            (setq last-start (or (car open) last-start)
                  last-sexp last-start open (cdr open)))
          (when (and targetdepth (= depth targetdepth))
            (setq done (1+ abs))))
         ((memq code '(9 10))
          (setq afterq t quoted-syntax raw)
          (unless tok-start (setq tok-start abs)))
         ((memq code '(7 15))
          (when (integerp tok-start) (setq last-sexp tok-start last-start tok-start))
          (setq instr (if (= code 15) t ch)
                scstart abs last-start abs tok-start nil)
          (when (eq commentstop 'syntax-table)
            (setq done (1+ abs))))
         ((memq code '(11 14))
          (when (integerp tok-start) (setq last-sexp tok-start last-start tok-start))
          (setq incomment (if (and (= code 11) (/= (logand raw 4194304) 0)) 1 t)
                scan-style (if (= code 14) 'syntax-table
                                (emacs-syntax-table--parse-comment-style raw 0))
                scstart abs tok-start nil)
          (when commentstop (setq done (1+ abs))))
         ((and (= code 6) tok-start))
         (t
          (when (integerp tok-start) (setq last-sexp tok-start last-start tok-start))
          (setq tok-start nil)))))
      (when (and (>= raw 65536) (not done) (not incomment) (not afterq)
                 (not start-pair) (/= (logand raw 327680) 0))
        (setq quoted-syntax raw))
      (setq i (1+ i)))
    (vector i depth mindepth open instr incomment scan-style afterq
            last-sexp last-start scstart tok-start quoted-syntax done)))

(declare-function nelisp--syntax-parse-run "ext:nelisp-runtime"
                  (region ascii scan end n offset targetdepth flags style))

(defun emacs-syntax-table--parse-native
    (region ascii tbl offset end n scan
     comment-escape targetdepth stopbefore commentstop)
  "Like `emacs-syntax-table--parse-interval' without a syntax property.
The runtime scans and updates SCAN in place; what it does not take is left
to the Lisp loop."
  (let ((flags (+ (if comment-escape 1 0) (if stopbefore 2 0)
                  (cond ((eq commentstop 'syntax-table) 8) (commentstop 4) (t 0))))
        miss last last-at)
    ;; The same character reported twice at one index was not recorded; the
    ;; Lisp loop then takes the rest.
    (while (and (setq miss (nelisp--syntax-parse-run
                            region ascii scan end n offset targetdepth flags
                            'syntax-table))
                (not (and (eql miss last) (eql (aref scan 0) last-at))))
      (setq last miss last-at (aref scan 0))
      ;; A character missing from the code cache; this records it.
      (emacs-syntax-table--parse-code tbl ascii miss nil))
    (if (or (aref scan 13) (>= (aref scan 0) end))
        scan
      (emacs-syntax-table--parse-interval
       region ascii tbl nil offset end n scan
       comment-escape targetdepth stopbefore commentstop))))

(defvar emacs-syntax-table--parse-roots nil
  "Live objects for the dynamically active partial parse.")

(defun emacs-syntax-table-parse-partial-sexp
    (from to &optional buffer table state targetdepth stopbefore commentstop)
  "Scan BUFFER from FROM to TO and return an Emacs parse-partial-sexp state.

The returned list mirrors the upstream 11-element state: (DEPTH
INNERMOST-START LAST-SEXP-START IN-STRING IN-COMMENT AFTER-QUOTE MIN-DEPTH
COMMENT-STYLE COMMENT-OR-STRING-START OPEN-PAREN-POSITIONS INTERNAL).  IN-STRING
is the opening quote character (or nil); OPEN-PAREN-POSITIONS is outermost
first.  Classification uses TABLE (default the current syntax table).  When
STATE (a value from a previous call) is given, parsing resumes from it.  When
TARGETDEPTH is non-nil scanning stops once the paren depth becomes equal to it;
when STOPBEFORE is non-nil scanning stops before the start of the next sexp.
Point is moved to the stop position (TO when neither limit fires).
Single and two-character comments, generic delimiters, comment styles,
nesting, escapes and continuation states use the raw syntax flag bits."
  (dolist (pos (list from to))
    (unless (or (integerp pos) (markerp pos))
      (signal 'wrong-type-argument (list 'integer-or-marker-p pos))))
  (when (markerp from) (setq from (marker-position from)))
  (when (markerp to) (setq to (marker-position to)))
  (when (and targetdepth (not (integerp targetdepth)))
    (signal 'wrong-type-argument (list 'fixnump targetdepth)))
  (unless (listp state)
    (signal 'wrong-type-argument (list 'listp state)))
  (let ((lo (if buffer
                (let ((nelisp-ec--current-buffer buffer)) (nelisp-ec-point-min))
              (point-min)))
        (hi (if buffer
                (let ((nelisp-ec--current-buffer buffer)) (nelisp-ec-point-max))
              (point-max))))
    (when (or (< from lo) (> from hi) (< to lo) (> to hi))
      (signal 'args-out-of-range (list (or buffer (current-buffer)) from to))))
  ;; Keep the continuation and the buffer subject (or host slice) reachable
  ;; across evaluator calls at property and propertization boundaries.
  (let* ((roots (vector state nil nil))
         (emacs-syntax-table--parse-roots roots)
         (tbl (or table (emacs-syntax-table-current)))
         (native (and (null buffer) (fboundp 'nelisp-buffer-p)
                      (nelisp-buffer-p (current-buffer)) (current-buffer)))
         (i from)
         (n (max from to))
         ;; Keep snapshot selection in the existing callable so this parser
         ;; stays below the bootstrap IR ceiling. Refreshes below use it too.
         (view (and native (emacs-syntax-table--parse-subject native from n)))
         (offset (if view (aref view 1) from))
         (stopping (or targetdepth stopbefore commentstop))
         (region (aset roots 1
                       (if view (aref view 0)
                         (and buffer
                              (let ((nelisp-ec--current-buffer buffer))
                                (nelisp-ec-buffer-substring from n))))))
         (region-end (if view (aref view 2) (if region n from)))
         (nelisp--syntax-propertize-limit
          (and native (fboundp 'nelisp--syntax-pending-propertize)
               (nelisp--syntax-pending-propertize)))
         (propertize-end (min n (or nelisp--syntax-propertize-limit n)))
         (parse-sexp-lookup-properties
          (and parse-sexp-lookup-properties
               (or buffer (not (fboundp 'nelisp-syntax-table-properties-p))
                   (and (< from propertize-end)
                        (nelisp-syntax-table-properties-p nil from propertize-end)))))
         (property-end (if parse-sexp-lookup-properties i propertize-end))
         syntax-property
         (ascii (emacs-syntax-table--parse-ascii-codes tbl))
         (depth (if (integerp (nth 0 state)) (nth 0 state) 0))
         (mindepth depth)
         (open (reverse (nth 9 state)))
         (instr (nth 3 state))
         (incomment (nth 4 state))
         (scan-style (nth 7 state))
         (afterq (nth 5 state))
         (last-sexp nil)
         (last-start nil)
         (comment-escape (bound-and-true-p comment-end-can-be-escaped))
         (scstart (nth 8 state))
         (tok-start (and afterq (not instr) 'continuation))
         (quoted-syntax (let ((syntax (nth 10 state)))
                          (and (integerp syntax) syntax)))
         (scan (aset roots 2 (vector (- i offset) depth mindepth open instr incomment
                                     scan-style afterq last-sexp last-start scstart
                                     tok-start quoted-syntax nil))))
    (while (and (< i n) (not (aref scan 13)))
      (when (>= i property-end)
        (when (>= i propertize-end)
          (nelisp--syntax-propertize-at i n)
          ;; The propertizer can move the gap or replace the store.
          (when native
            (setq view (emacs-syntax-table--parse-subject native i n)
                  offset (aref view 1)
                  region-end (aref view 2)
                  region (aset roots 1 (aref view 0)))
            (aset scan 0 (- i offset)))
          (setq ascii (emacs-syntax-table--parse-ascii-codes tbl)
                propertize-end
                (if nelisp--syntax-propertize-limit
                    (min n nelisp--syntax-propertize-limit)
                  n)))
        ;; The propertizer can change the effective property at the next boundary.
        (setq syntax-property
              (and parse-sexp-lookup-properties
                   (if buffer
                       (emacs-buffer-get-text-property i 'syntax-table buffer)
                     (get-text-property i 'syntax-table)))
              property-end
              (if parse-sexp-lookup-properties
                  (if buffer
                      (emacs-buffer-next-property-change i buffer propertize-end)
                    (next-single-property-change i 'syntax-table nil propertize-end))
                propertize-end)))
      (when (>= i region-end)
        (if native
            (setq view (emacs-syntax-table--parse-subject native i n)
                  offset (aref view 1)
                  region-end (aref view 2)
                  region (aset roots 1 (aref view 0)))
          (setq offset i
                region-end (if stopping (min n (+ i 512)) n)
                region (aset roots 1 (buffer-substring-no-properties i region-end)))
          (when (and (multibyte-string-p region)
                     (= (length region) (string-bytes region)))
            (setq region (aset roots 1 (string-as-unibyte region)))))
        (aset scan 0 (- i offset)))
      (setq scan (aset roots 2
                       (if (and (null syntax-property)
                                (or (null targetdepth) (integerp targetdepth))
                                (fboundp 'nelisp--syntax-parse-run))
                           (emacs-syntax-table--parse-native
                            region ascii tbl offset
                            (- (min property-end region-end) offset) (- n offset) scan
                            comment-escape targetdepth stopbefore commentstop)
                         (emacs-syntax-table--parse-interval
                          region ascii tbl syntax-property offset
                          (- (min property-end region-end) offset) (- n offset) scan
                          comment-escape targetdepth stopbefore commentstop))))
      (setq i (+ offset (aref scan 0))))
    (let ((tok-start (aref scan 11))
          (stop-pos (or (aref scan 13) (max from to))))
      (when (and (integerp tok-start)
        (not (aref scan 4))
        (not (aref scan 5))
                 (not (aref scan 7))
        (not (aref scan 13)))
        (aset scan 8 tok-start))
      (if buffer
          (let ((nelisp-ec--current-buffer buffer)) (nelisp-ec-goto-char stop-pos))
        (goto-char stop-pos))
      (list (aref scan 1)
        (car (aref scan 3)) (aref scan 8) (aref scan 4)
            (aref scan 5) (aref scan 7) (aref scan 2) (aref scan 6)
            (aref scan 10)
        (reverse (aref scan 3)) (aref scan 12)))))

(defun emacs-syntax-table--entry-at (pos)
  "Return the raw syntax code at POS in the current buffer."
  (let ((entry (emacs-char-table-ref (emacs-syntax-table-current)
                                     (char-after pos))))
    (if (consp entry) (car entry) 2)))

(defun emacs-syntax-table--comment-start (pos limit)
  "Return (WIDTH STYLE NESTED) for a comment beginning at POS, or nil."
  (when (< pos limit)
    (let* ((raw (emacs-syntax-table--entry-at pos))
           (code (logand raw 255))
           (second (and (< (1+ pos) limit)
                        (emacs-syntax-table--entry-at (1+ pos))))
           (width (cond ((memq code '(11 14)) 1)
                        ((and (/= (logand raw 65536) 0) second
                              (/= (logand second 131072) 0)) 2))))
      (when width
        (let ((flags (if (= width 2) second raw)))
          (list width (if (= code 14) 'syntax-table
                        (/= (logand flags 2097152) 0))
                (/= (logand flags 4194304) 0)))))))

(defun emacs-syntax-table--comment-end (pos limit style)
  "Return the width of the comment terminator at POS for STYLE, or nil."
  (when (< pos limit)
    (let* ((raw (emacs-syntax-table--entry-at pos))
           (code (logand raw 255))
           (second (and (< (1+ pos) limit)
                        (emacs-syntax-table--entry-at (1+ pos)))))
      (if (eq style 'syntax-table)
          (and (= code 14) 1)
        (cond
         ((and (= code 12) (eq style (/= (logand raw 2097152) 0))) 1)
         ((and (/= (logand raw 262144) 0) second
               (/= (logand second 524288) 0)
               (eq style (/= (logand raw 2097152) 0))) 2))))))

(defun emacs-syntax-table--quoted-at-p (pos)
  "Return non-nil if POS follows an odd run of escape or character quotes."
  (let ((cursor (1- pos)) (quoted nil))
    (while (and (>= cursor (point-min))
                (memq (logand (emacs-syntax-table--entry-at cursor) 255) '(9 10)))
      (setq quoted (not quoted) cursor (1- cursor)))
    quoted))

(defun emacs-syntax-table--skip-comment (pos limit start)
  "Scan the comment START at POS; return (END . COMPLETE)."
  (let ((cursor (+ pos (car start))) (depth 1) (style (nth 1 start))
        (nested (nth 2 start)))
    (while (and (< cursor limit) (> depth 0))
      (let ((end (emacs-syntax-table--comment-end cursor limit style))
            (inner (and nested
                        (emacs-syntax-table--comment-start cursor limit))))
        (cond
         (end (setq depth (1- depth) cursor (+ cursor end)))
         ((and inner (eq style (nth 1 inner)) (nth 2 inner))
          (setq depth (1+ depth) cursor (+ cursor (car inner))))
         (t (setq cursor (1+ cursor))))))
    (cons cursor (= depth 0))))

(defun emacs-syntax-table--backward-comment-cursor (table lo hi &optional text)
  "Prepare a backward syntax scan cursor for TABLE in LO through HI."
  (let ((text (or text
                  (and (fboundp 'nelisp-buffer-p)
                       (let ((buffer (current-buffer)))
                         (when (nelisp-buffer-p buffer)
                           ;; Bounds exclude the spare tail of a live store.
                           (if (and (= (aref buffer 14) (aref buffer 18))
                                    (= (aref buffer 17) (aref buffer 18)))
                               (aref buffer 2)
                             buffer))))))
        (lookup (and parse-sexp-lookup-properties
                     (or (not (fboundp 'nelisp-syntax-table-properties-p))
                         (nelisp-syntax-table-properties-p)))))
    (vector (or text (buffer-substring-no-properties lo hi))
            (if text 1 lo) table
            (emacs-syntax-table--parse-ascii-codes table)
            lo hi lo (if lookup lo hi) nil)))

(defun emacs-syntax-table--backward-comment-property (cursor pos)
  "Refresh CURSOR's syntax-table interval at POS."
  (let ((prop (get-text-property pos 'syntax-table)))
    (aset cursor 6
          (previous-single-property-change (1+ pos) 'syntax-table nil
                                           (aref cursor 4)))
    (aset cursor 7
          (next-single-property-change pos 'syntax-table nil (aref cursor 5)))
    (aset cursor 8 prop)
    prop))

(defsubst emacs-syntax-table--backward-comment-char (cursor pos)
  ;; Keep the string arm a single expression, avoiding two argument writes
  ;; on every interpreted cursor read.
  (if (stringp (aref cursor 0))
      (aref (aref cursor 0) (- pos (aref cursor 1)))
    (nelisp--gb-char (aref cursor 0) (- pos (aref cursor 1)))))

(defsubst emacs-syntax-table--backward-comment-code (cursor pos)
  (let* ((ch (emacs-syntax-table--backward-comment-char cursor pos))
         (prop (if (and (>= pos (aref cursor 6)) (< pos (aref cursor 7)))
                   (aref cursor 8)
                 (emacs-syntax-table--backward-comment-property cursor pos)))
         (ascii (aref cursor 3)))
    (if (and (null prop) (< ch 128))
        (aref ascii ch)
      (emacs-syntax-table--parse-code (aref cursor 2) ascii ch prop))))

(defun emacs-syntax-table--backward-comment-quoted-p (cursor pos)
  "Return whether POS follows an odd run of escape or character quotes."
  (let ((lo (aref cursor 4)) (quoted nil))
    (while (and (> pos lo)
                (memq (logand (emacs-syntax-table--backward-comment-code
                               cursor (1- pos)) 255)
                      '(9 10)))
      (setq pos (1- pos) quoted (not quoted)))
    quoted))

(defun emacs-syntax-table--backward-comment-parse (lo end style nested)
  "Resolve an ambiguous end delimiter by parsing up to END from LO."
  (save-excursion
    (let (candidate)
      (while (< lo end)
        (let* ((state (parse-partial-sexp lo end))
               (depth (nth 4 state))
               (start (nth 8 state)))
          (cond
           ((and (eq depth (if nested 1 t)) (eq (nth 7 state) style))
            (setq candidate start lo end))
           (depth (setq lo (+ start 2)))
           (t (setq lo end)))))
      candidate)))

(defun emacs-syntax-table--backward-comment-start (cursor end style nested)
  "Find the starter matching the comment end delimiter at END.
Look back through local syntax first.  Ambiguous overlapping delimiters
or mixed quote styles require a forward parse, as in GNU back_comment."
  (let ((lo (aref cursor 4)) (pos end) (right 0) (depth 1)
        candidate quote mixed-quotes mixed-comments)
    (catch 'start
      (while (> pos lo)
        (setq pos (1- pos))
        (let* ((raw (emacs-syntax-table--backward-comment-code cursor pos))
               (code (logand raw 255)))
          ;; Unflagged whitespace, punctuation, word and symbol classes only
          ;; carry RAW to the next iteration; they cannot change this state.
          (unless (and (<= 0 raw) (< raw 4))
            (let* ((pair-start (and (/= (logand raw 65536) 0)
                                    (/= (logand right 131072) 0)
                                    (eq (emacs-syntax-table--parse-comment-style right raw)
                                        style)
                                    (eq (/= (logand (logior raw right) 4194304) 0)
                                        nested)))
                   (pair-end (and (/= (logand raw 262144) 0)
                                  (/= (logand right 524288) 0))))
              (when (and (> pos lo) (or pair-end pair-start (= code 11)))
                (let ((left (emacs-syntax-table--backward-comment-code cursor (1- pos))))
                  (when (or (and (or pair-start (= code 11) nested)
                                 (/= (logand raw 524288) 0)
                                 (/= (logand left 262144) 0))
                            (and (or pair-end nested)
                                 (/= (logand raw 131072) 0)
                                 (/= (logand left 65536) 0)
                                 (eq (emacs-syntax-table--parse-comment-style raw right)
                                     style)))
                    (throw 'start
                           (emacs-syntax-table--backward-comment-parse
                            lo end style nested)))))
              (when (and pair-start (not candidate))
                (setq pair-end nil))
              (cond (pair-end (setq code 12))
                    (pair-start (setq code 11)))
              (unless (or (and (= code 11) (not pair-start)
                               (or (not (eq (emacs-syntax-table--parse-comment-style raw 0)
                                            style))
                                   (not (eq (/= (logand raw 4194304) 0) nested))))
                          ;; Ordinary word/punctuation characters cannot change
                          ;; the backward comment state. Only test quoting for a
                          ;; syntax class consumed by the cases below.
                          (and (memq code '(4 7 11 12 14 15))
                               (or (/= code 12)
                                   (bound-and-true-p comment-end-can-be-escaped))
                               (emacs-syntax-table--backward-comment-quoted-p cursor pos)))
                (cond
                 ((memq code '(7 14 15))
                  (let ((delimiter (pcase code
                                     (7 (emacs-syntax-table--backward-comment-char cursor pos))
                                     (14 'comment-fence)
                                     (15 'string-fence))))
                    (cond ((null quote) (setq quote delimiter))
                          ((eq quote delimiter) (setq quote nil))
                          (t (setq mixed-quotes t)))))
                 ((= code 11)
                  (when (or quote mixed-quotes mixed-comments)
                    (throw 'start
                           (emacs-syntax-table--backward-comment-parse
                            lo end style nested)))
                  (if nested
                      (progn
                        (setq depth (1- depth))
                        (when (= depth 0) (throw 'start pos)))
                    (setq candidate pos)))
                 ((= code 12)
                  (if (and (eq (emacs-syntax-table--parse-comment-style raw 0) style)
                           (eq (/= (logand (logior raw (if pair-end right 0)) 4194304) 0)
                               nested))
                      (if nested (setq depth (1+ depth)) (throw 'start candidate))
                    (unless (and (null candidate)
                                 (= (emacs-syntax-table--backward-comment-char cursor pos)
                                    ?\n))
                      (setq mixed-comments t))))
                 ((and (= code 4) (bound-and-true-p open-paren-in-column-0-is-defun-start)
                       (not (bound-and-true-p comment-use-syntax-ppss))
                       (or (= pos lo)
                           (= (emacs-syntax-table--backward-comment-char cursor (1- pos))
                              ?\n)))
                  (throw 'start candidate))))))
          (setq right raw)))
      candidate)))

(defun emacs-syntax-table--backward-comment-1 (cursor pos &optional exact)
  "Skip whitespace and one comment before POS.  Return (POINT . FOUND).
When EXACT is non-nil, check for a comment ending immediately before POS."
  (let ((lo (aref cursor 4)) found done)
    (while (and (> pos lo) (not done))
      (let* ((at (1- pos))
             (raw (emacs-syntax-table--backward-comment-code cursor at))
             (code (logand raw 255))
             (quoted (emacs-syntax-table--backward-comment-quoted-p cursor at))
             (left (and (> at lo) (/= (logand raw 524288) 0)
                        (emacs-syntax-table--backward-comment-code cursor (1- at))))
             (pair (and left (/= (logand left 262144) 0)
                        (not (emacs-syntax-table--backward-comment-quoted-p
                              cursor (1- at))))))
        (cond
         ((or pair (= code 12))
          (unless (and quoted (bound-and-true-p comment-end-can-be-escaped))
            (let ((main (if pair left raw))
                  (other (if pair raw 0)))
              (setq found (emacs-syntax-table--backward-comment-start
                           cursor (if pair (1- at) at)
                           (emacs-syntax-table--parse-comment-style main other)
                           (/= (logand (logior main other) 4194304) 0))))))
         ((= code 14)
          (let ((fence at))
            (while (and (> fence lo) (not found))
              (setq fence (1- fence))
              (when (and (= (logand (emacs-syntax-table--backward-comment-code
                                    cursor fence) 255) 14)
                         (not (emacs-syntax-table--backward-comment-quoted-p
                               cursor fence)))
                (setq found fence))))))
        (cond
         (found (setq pos found done t))
         (exact (setq done t))
         ((and (not pair) (= code 0) (not quoted)) (setq pos at))
         ((and (or pair (= code 12))
               (= (emacs-syntax-table--backward-comment-char cursor at) ?\n))
          (setq pos (if pair (1- at) at)))
         (t (setq done t)))))
    (cons pos (and found t))))

(defun emacs-syntax-table--comment-ending-at (table text lo hi pos)
  "Return the start of a comment whose terminator ends at POS."
  (let ((result (emacs-syntax-table--backward-comment-1
                 (emacs-syntax-table--backward-comment-cursor table lo hi text)
                 pos t)))
    (and (cdr result) (car result))))

(declare-function nelisp--forward-comment-1 nil (buf hi pos &optional table))

(defun emacs-syntax-table-forward-comment (count)
  "Skip COUNT comments in the current buffer, returning t on completion.
Use the current syntax table, including paired, fenced, styled and nested
comments.  Whitespace is skipped only while looking for the next comment."
  (unless (integerp count)
    (signal 'wrong-type-argument (list 'fixnump count)))
  (let* ((remaining (abs count)) (pos (point)) (lo (point-min))
         (hi (point-max)) (done nil)
         (buffer (and (> count 0) (fboundp 'nelisp--forward-comment-1)
                      (fboundp 'nelisp-buffer-p)
                      (nelisp-buffer-p (current-buffer)) (current-buffer)))
         (table (emacs-syntax-table-current))
         (nelisp--syntax-propertize-limit
          (and (< count 0) (fboundp 'nelisp--syntax-pending-propertize)
               (nelisp--syntax-pending-propertize)))
         (parse-sexp-lookup-properties parse-sexp-lookup-properties)
         cursor)
    (when (< count 0)
      (when (and nelisp--syntax-propertize-limit (> pos lo)
                 (>= (1- pos) nelisp--syntax-propertize-limit))
        (nelisp--syntax-propertize-at (1- pos)))
      (setq cursor (emacs-syntax-table--backward-comment-cursor table lo hi)))
    (while (and (> remaining 0) (not done))
      (let ((result
             (cond
              (cursor (emacs-syntax-table--backward-comment-1 cursor pos))
              (buffer (nelisp--forward-comment-1 buffer hi pos table))
              (t
               (while (and (< pos hi)
                           (memq (logand (emacs-syntax-table--entry-at pos) 255)
                                 '(0 12)))
                 (setq pos (1+ pos)))
               (let ((start (emacs-syntax-table--comment-start pos hi)))
                 (when start (emacs-syntax-table--skip-comment pos hi start)))))))
        (when result (setq pos (car result)))
        (if (cdr result) (setq remaining (1- remaining))
          (setq done t))))
    (goto-char pos)
    (= remaining 0)))

(when (emacs-syntax-table--install-function-p 'forward-comment)
  (defalias 'forward-comment #'emacs-syntax-table-forward-comment))

(when (emacs-syntax-table--install-function-p 'syntax-table-p)
  (defun syntax-table-p (object)
    "Return t for a syntax char-table, including bootstrap syntax records."
    (and (emacs-char-table-p object)
         (eq (emacs-char-table-subtype object) 'syntax-table))))

(defconst emacs-syntax-table--code-designators
  (vconcat emacs-syntax-table--code-spec)
  "Vector of the designators indexed by raw syntax class.")

(defun emacs-syntax-table--char-syntax-slow (char)
  "`char-syntax' for what `nelisp--char-syntax' declines."
  ;; syntax.c Fchar_syntax: the bytes of a unibyte buffer are raw bytes.
  (emacs-syntax-table-char-syntax
   (if (and (integerp char) (< 127 char 256)
            (not enable-multibyte-characters))
       (+ char #x3fff00)
     char)))

(when (emacs-syntax-table--install-function-p 'char-syntax)
  (defun char-syntax (char)
    "Return the syntax class designator character for CHAR (current table)."
    (if (and (integerp char) (<= 0 char) (< char 128)
             emacs-char-table--fast-aref-p)
        ;; The native bridge uses the live buffer-local variable cell.
        (let* ((table (or emacs-syntax-table--current
                          (and (boundp emacs-syntax-table--local-key)
                               (symbol-value emacs-syntax-table--local-key))
                          emacs-syntax-table--standard-char-table
                          (emacs-syntax-table-standard)))
               (entry (aref table char))
               (code (if (consp entry) (car entry)
                       (if (integerp entry) entry 0))))
          (aref emacs-syntax-table--code-designators (logand code 255)))
      (emacs-syntax-table--char-syntax-slow char)))
  (when (fboundp 'nelisp--char-syntax)
    (defalias 'char-syntax (symbol-function 'nelisp--char-syntax)))
  ;; The byte-code `char-syntax' opcode calls a provider frozen before this
  ;; file, which knows none of these tables.  GNU's Bchar_syntax calls
  ;; Fchar_syntax itself, so give the opcode the function installed here.
  (let ((cell (and (boundp 'nelisp--bytecode-lisp-providers)
                   (assq 'char-syntax nelisp--bytecode-lisp-providers))))
    (when cell
      (setcdr cell (symbol-function 'char-syntax))
      (defalias 'nelisp--bytecode-char-syntax (cdr cell))))
  ;; gnu562: recognized by the prelude's `capitalize' / `upcase-initials'
  ;; fast path, which then fetches the current table once per string.
  (defvar emacs-syntax-table--char-syntax-def (symbol-function 'char-syntax)
    "The `char-syntax' this file installed."))

(when (emacs-syntax-table--install-function-p 'standard-syntax-table)
  (defun standard-syntax-table ()
    "Return the standard syntax char-table."
    (emacs-syntax-table-standard)))

(when (emacs-syntax-table--install-function-p 'make-syntax-table)
  (defun make-syntax-table (&optional parent)
    "Return a new syntax char-table inheriting from PARENT or the standard."
    (emacs-syntax-table-make parent)))

(when (emacs-syntax-table--install-function-p 'copy-syntax-table)
  (defun copy-syntax-table (&optional table)
    "Return a copy of TABLE, or of the standard syntax table."
    (let ((source (or table (emacs-syntax-table-standard))))
      (emacs-syntax-table--check-table source)
      (emacs-char-table-copy source))))

(unless (boundp 'emacs-lisp-mode-syntax-table)
  ;; Fallback for runtimes whose prelude did not define the table.  It
  ;; mirrors GNU `lisp-data-mode-syntax-table' as `emacs-lisp-mode'
  ;; sees it (lisp-mode.el), matching the prelude's
  ;; `nelisp--syntax-build-emacs-lisp-table': every non-alphanumeric
  ;; ASCII character is a symbol constituent, then the explicit entries.
  (defvar emacs-lisp-mode-syntax-table
    (let ((table (make-syntax-table))
          (c 0))
      (while (< c 128)
        (unless (or (and (>= c ?0) (<= c ?9))
                    (and (>= c ?a) (<= c ?z))
                    (and (>= c ?A) (<= c ?Z)))
          (modify-syntax-entry c "_" table))
        (setq c (1+ c)))
      (modify-syntax-entry ?\t " " table)
      (modify-syntax-entry ?\n ">" table)
      (modify-syntax-entry ?\f " " table)
      (modify-syntax-entry ?\s " " table)
      (modify-syntax-entry ?\; "<" table)
      (modify-syntax-entry ?\" "\"" table)
      (modify-syntax-entry ?\\ "\\" table)
      (modify-syntax-entry ?# "'" table)
      (modify-syntax-entry ?' "'" table)
      (modify-syntax-entry ?` "'" table)
      (modify-syntax-entry ?, "'" table)
      (modify-syntax-entry ?\( "()" table)
      (modify-syntax-entry ?\) ")(" table)
      (modify-syntax-entry ?\[ "(]" table)
      (modify-syntax-entry ?\] ")[" table)
      table)
    "Syntax table for Emacs Lisp mode, laid out as GNU `lisp-data-mode'."))

(when (and (emacs-syntax-table--standalone-p)
           (emacs-char-table--native-syntax-p emacs-lisp-mode-syntax-table))
  ;; The mode retains a pre-bundle table.  Expose its sparse view so ordinary
  ;; array access uses the native vector bridge, preserving all local entries.
  (setq emacs-lisp-mode-syntax-table
        (emacs-char-table--storage emacs-lisp-mode-syntax-table)))

(when (emacs-syntax-table--install-function-p 'string-to-syntax)
  (defun string-to-syntax (descriptor)
    "Parse DESCRIPTOR into a raw (CLASS-CODE . MATCH) syntax cons."
    (emacs-syntax-table-string-to-syntax descriptor)))

(when (emacs-syntax-table--install-function-p 'modify-syntax-entry)
  (defun modify-syntax-entry (char descriptor &optional table)
    "Set CHAR's syntax to DESCRIPTOR in TABLE (default current)."
    (emacs-syntax-table-modify-entry char descriptor table)))

(when (emacs-syntax-table--install-function-p 'syntax-table)
  (defun syntax-table ()
    "Return the current syntax char-table."
    (emacs-syntax-table-current)))

(defvar emacs-syntax-table--own-setter nil
  "Non-nil when `set-syntax-table' is this library's definition, so
`with-syntax-table' may restore through `emacs-syntax-table-set-current'.")

(when (emacs-syntax-table--install-function-p 'set-syntax-table)
  (setq emacs-syntax-table--own-setter t)
  (defun set-syntax-table (table)
    "Make TABLE the current buffer's syntax char-table and return TABLE.
Signal `wrong-type-argument' unless TABLE has syntax-table subtype."
    (emacs-syntax-table--check-table table)
    (emacs-syntax-table-set-current table)))

(when (emacs-syntax-table--install-function-p 'with-syntax-table)
  (defmacro with-syntax-table (table &rest body)
    "Evaluate BODY with TABLE as the current buffer's syntax char-table.
As GNU subr.el: set the table of the current buffer and restore the previous
table in that buffer afterwards.  Other buffers, including ones created inside
BODY, keep their own table (a new buffer starts with the standard table)."
    (declare (indent 1) (debug t))
    (let ((old-table (make-symbol "table"))
          (old-buffer (make-symbol "buffer")))
      `(let ((,old-table (syntax-table))
             (,old-buffer (current-buffer)))
         (unwind-protect
             (progn (set-syntax-table ,table) ,@body)
           ;; The saved table came from `syntax-table', so the restore needs
           ;; no type check; and when OLD-BUFFER is still current, switching
           ;; to it is a no-op (a killed one still errors in `set-buffer').
           ,(let ((restore (if emacs-syntax-table--own-setter
                               `(emacs-syntax-table-set-current ,old-table)
                             `(set-syntax-table ,old-table))))
              `(if (eq (current-buffer) ,old-buffer)
                   ,restore
                 (save-current-buffer
                   (set-buffer ,old-buffer)
                   ,restore))))))))

(when (emacs-syntax-table--install-function-p 'parse-partial-sexp)
  (defun parse-partial-sexp (from to &optional targetdepth stopbefore
                                  state commentstop)
    "Parse the current buffer from FROM to TO, returning a syntactic state.
STATE resumes from a previous call; TARGETDEPTH and STOPBEFORE bound the scan
and move point to the stop position.  COMMENTSTOP is accepted for call
compatibility and stops at comment boundaries."
    (emacs-syntax-table-parse-partial-sexp
     from to nil nil state targetdepth stopbefore commentstop)))



;;;; --- skip-syntax-forward / skip-syntax-backward ---------------------------
;; The prelude's `nelisp--skip-syntaxes' resolves the table through its own
;; per-buffer registry, so `with-syntax-table' (a dynamic binding here) and a
;; table-valued `syntax-table' text property were ignored.  This is GNU
;; syntax.c `skip_syntaxes' over live buffer characters, resolving the
;; table through `emacs-syntax-table-current'.

;; Per-call setup used to dominate (a 256-slot fastmap vector, an assq per
;; class char, a whole-buffer string copy).  The class fastmap is now cached by
;; the syntax string's content (built once, read-only afterwards); text is
;; read with the native `char-after'; the table lookup is inlined.
(defvar emacs-syntax-table--skip-map-cache (make-hash-table :test 'equal)
  "Content-keyed cache: SYNTAX string -> 256-slot class fastmap (t or nil).")
(defvar emacs-syntax-table--skip-last-syntax nil
  "Private copy of the SYNTAX string whose fastmap is `--skip-last-map'.")
(defvar emacs-syntax-table--skip-last-map nil
  "Fastmap of `emacs-syntax-table--skip-last-syntax'.")

(defun emacs-syntax-table--skip-fastmap (syntax)
  "Return the GNU `skip_syntaxes' fastmap of SYNTAX: slot CODE is t iff
raw class code CODE is skipped (leading ^ complements all 256 slots).
Results are cached by content; the cache keys are private copies, so
mutating the caller's string later cannot corrupt them.  The returned
vector is shared and must not be modified."
  (if (equal syntax emacs-syntax-table--skip-last-syntax)
      emacs-syntax-table--skip-last-map
    (let ((map (gethash syntax emacs-syntax-table--skip-map-cache)))
      (unless map
        (let* ((n (length syntax)) (i 0)
               (neg (and (> n 0) (= (logand (aref syntax 0) 255) ?^))))
          (setq map (make-vector 256 neg))
          (when neg (setq i 1))
          (while (< i n)
            (let* ((char (logand (aref syntax i) 255))
                   (code (or (cdr (assq char nelisp--syntax-spec-codes)) 255)))
              (aset map code (not neg)))
            (setq i (1+ i)))
          (when (>= (hash-table-count emacs-syntax-table--skip-map-cache) 64)
            (clrhash emacs-syntax-table--skip-map-cache))
          (puthash (copy-sequence syntax) map emacs-syntax-table--skip-map-cache)))
      (setq emacs-syntax-table--skip-last-syntax (copy-sequence syntax)
            emacs-syntax-table--skip-last-map map)
      map)))

(declare-function nelisp--syntax-scan-ascii nil (table))
(declare-function nelisp-syntax-table-properties-p nil (&optional include-overlays from to))

(defun emacs-syntax-table--skip-syntaxes (forward syntax limit)
  "GNU `skip_syntaxes': skip classes in SYNTAX from point, return the distance."
  ;; Bind the cursor origin before the first call, keeping loop reads lexical.
  (let ((origin (if forward 1 2)))
    (unless (stringp syntax)
      (signal 'wrong-type-argument (list 'stringp syntax)))
    (let* ((buffer (and (boundp 'nelisp--current-buffer) nelisp--current-buffer))
           (lo (if buffer (nelisp-point-min buffer) (point-min)))
           (hi (if buffer (nelisp-point-max buffer) (point-max)))
           (start (if buffer (nelisp-point buffer) (point))))
      (cond ((null limit) (setq limit (if forward hi lo)))
            ((markerp limit)
             (setq limit (or (marker-position limit)
                             (signal 'error '("Marker does not point anywhere")))))
            ((not (integerp limit))
             (signal 'wrong-type-argument (list 'integer-or-marker-p limit))))
      (setq limit (max lo (min hi limit)))
      (if (if forward (>= start limit) (<= start limit))
          0
        (let* ((map (if (equal syntax emacs-syntax-table--skip-last-syntax)
                        emacs-syntax-table--skip-last-map
                      (emacs-syntax-table--skip-fastmap syntax)))
               ;; Same result as `emacs-syntax-table-current' with the
               ;; standalone no-buffer-local-table shortcut inlined.
               (table (or emacs-syntax-table--current
                          (if (and (fboundp 'nelisp--repr)
                                   (not (boundp emacs-syntax-table--local-key)))
                              (or emacs-syntax-table--standard-char-table
                                  (emacs-syntax-table-standard))
                            (emacs-syntax-table-current))))
               ;; Reuse a current memo, or select the contiguous side of a
               ;; single-byte gap once for the whole requested scan.
               (memo (and buffer (aref buffer 15)))
               (text (cond ((and memo (= (car memo) (aref buffer 11)))
                            (cdr memo))
                           ((and buffer (= (aref buffer 14) (aref buffer 18)))
                            (let ((gap (1+ (aref buffer 13))))
                              (cond
                               ((= (aref buffer 17) (aref buffer 18)) (aref buffer 2))
                               ((<= (if forward limit start) gap) (aref buffer 2))
                               ((>= (if forward start limit) gap)
                                (setq origin (- origin (- (length (aref buffer 2))
                                                          (aref buffer 18))))
                                (aref buffer 2)))))))
               (plsp (and (boundp 'parse-sexp-lookup-properties)
                          parse-sexp-lookup-properties
                          (or (not buffer)
                              (bound-and-true-p default-text-properties)
                              (bound-and-true-p char-property-alias-alist)
                              (not (fboundp 'nelisp-syntax-table-properties-p))
                              (nelisp-syntax-table-properties-p t))))
               (ascii (and (not plsp) (fboundp 'nelisp--syntax-scan-ascii)
                           (nelisp--syntax-scan-ascii table)))
               (pos start) (c nil) (e nil))
          ;; A raw entry is (CODE . MATCHING-CHAR) with flags in CODE's high
          ;; bits; anything else counts as class 0.
          (if forward
              (while (and (< pos limit)
                          (progn
                            (setq c (cond (text (aref text (- pos origin)))
                                          (buffer (nelisp--gb-char buffer (1- pos)))
                                          (t (char-after pos))))
                            (setq e (cond (plsp (emacs-syntax-table--skip-prop-entry table pos c))
                                          ((and ascii (< c 128)) (aref ascii c))
                                          (t (aref table c))))
                            (aref map (if (consp e) (logand (car e) 255) 0))))
                (setq pos (1+ pos)))
            (while (and (> pos limit)
                        (progn
                          (setq c (cond (text (aref text (- pos origin)))
                                        (buffer (nelisp--gb-char buffer (- pos 2)))
                                        (t (char-after (1- pos)))))
                          (setq e (cond (plsp (emacs-syntax-table--skip-prop-entry table (1- pos) c))
                                        ((and ascii (< c 128)) (aref ascii c))
                                        (t (aref table c))))
                          (aref map (if (consp e) (logand (car e) 255) 0))))
              (setq pos (1- pos))))
          (goto-char pos)
          (- pos start))))))

(defun emacs-syntax-table--skip-prop-entry (table at c)
  "Raw syntax entry of char C at AT honouring `syntax-table' properties."
  (let ((prop (get-char-property at 'syntax-table)))
    (cond ((consp prop) prop)
          ((and prop (emacs-char-table-p prop)
                (eq (emacs-char-table-subtype prop) 'syntax-table))
           (aref prop c))
          (t (aref table c)))))

(when (and (fboundp 'nelisp--skip-syntaxes)
           (emacs-syntax-table--install-function-p 'skip-syntax-forward))
  (defun skip-syntax-forward (syntax &optional limit)
    "Move forward across chars in syntax classes SYNTAX, stopping at LIMIT.
If SYNTAX starts with ^, skip classes absent from the rest of SYNTAX.
Return the distance traveled, either zero or positive."
    (if (and parse-sexp-lookup-properties (< syntax-propertize--done (point-max)))
        (nelisp--syntax-skip-forward
         #'emacs-syntax-table--skip-syntaxes syntax limit)
      (emacs-syntax-table--skip-syntaxes t syntax limit)))
  (defun skip-syntax-backward (syntax &optional limit)
    "Move backward across chars in syntax classes SYNTAX, stopping at LIMIT.
If SYNTAX starts with ^, skip classes absent from the rest of SYNTAX.
Return the distance traveled, either zero or negative."
    (when (and parse-sexp-lookup-properties (< syntax-propertize--done (point-max)))
      (nelisp--syntax-ready-before (point)))
    (emacs-syntax-table--skip-syntaxes nil syntax limit)))

(provide 'emacs-syntax-table)

;;; emacs-syntax-table.el ends here

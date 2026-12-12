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

(defvar emacs-syntax-table--buffer-local nil
  "Current native buffer's syntax table, or nil for the standard table.")

(defconst emacs-syntax-table--native-buffers (fboundp 'nelisp--repr)
  "Non-nil when buffer switching publishes locals in their value cells.")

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
      (if emacs-syntax-table--native-buffers
          emacs-syntax-table--buffer-local
        (let ((buf (emacs-syntax-table--buffer)))
          (and buf
               (fboundp 'emacs-buffer-local-variable-p)
               (emacs-buffer-local-variable-p emacs-syntax-table--local-key buf)
               (emacs-buffer-buffer-local-value emacs-syntax-table--local-key buf))))
      emacs-syntax-table--standard-char-table
      (emacs-syntax-table-standard)))

(when emacs-syntax-table--native-buffers
  ;; Keep prelude scanners, including `backward-prefix-chars', on the
  ;; same table as the public editor API.
  (defalias 'nelisp--syntax-current-table #'emacs-syntax-table-current))

(defun emacs-syntax-table-set-current (table)
  "Make TABLE the syntax char-table of the current buffer (buffer-local).
Normalize bootstrap records to their shared sparse view so array access
uses the native bridge.  Falls back to a global setting without a buffer."
  (unless (and emacs-syntax-table--native-buffers
               (eq table emacs-syntax-table--buffer-local))
    (setq table (emacs-char-table--storage table))
    (if emacs-syntax-table--native-buffers
        (if emacs-syntax-table--buffer-local
            (setq emacs-syntax-table--buffer-local table)
          (set (make-local-variable emacs-syntax-table--local-key) table))
      (let ((buf (emacs-syntax-table--buffer)))
        (if (and buf (fboundp 'emacs-buffer-set-buffer-local-value))
            (emacs-buffer-set-buffer-local-value emacs-syntax-table--local-key buf table)
          (setq emacs-syntax-table--current table)))))
  table)

(defun emacs-syntax-table-make (&optional parent)
  "Return a fresh syntax char-table inheriting from PARENT (default standard)."
  (let ((tbl (emacs-char-table-make 'syntax-table nil)))
    (emacs-char-table-set-parent tbl (or parent (emacs-syntax-table-standard)))
    tbl))

(defun emacs-syntax-table--designator-code (designator)
  "Return the syntax class code for DESIGNATOR, signaling invalid letters."
  (if (eq designator ?-)
      0
    (let ((i 0) (n (length emacs-syntax-table--code-spec)) result)
      (while (< i n)
        (when (eq (aref emacs-syntax-table--code-spec i) designator)
          (setq result i i n))
        (setq i (1+ i)))
      (or result (error "Invalid syntax description letter: %c" designator)))))

(defun emacs-syntax-table-string-to-syntax (descriptor)
  "Parse DESCRIPTOR's class, matching character and syntax flags."
  (unless (stringp descriptor)
    (signal 'wrong-type-argument (list 'stringp descriptor)))
  (let* ((code (emacs-syntax-table--designator-code
                (if (> (length descriptor) 0) (aref descriptor 0) 0)))
         (match (and (> (length descriptor) 1)
                     (not (eq (aref descriptor 1) ?\s))
                     (aref descriptor 1)))
         (i 2))
    (while (< i (length descriptor))
      (let ((flag (cdr (assq (aref descriptor i)
                            '((?1 . 65536) (?2 . 131072) (?3 . 262144)
                              (?4 . 524288) (?p . 1048576) (?b . 2097152)
                              (?n . 4194304) (?c . 8388608))))))
        (when flag (setq code (logior code flag))))
      (setq i (1+ i)))
    ;; Inherit syntax is represented by a nil entry, rather than class 13.
    (unless (= (logand code 255) 13) (cons code match))))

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
  (let* ((tbl (or table (emacs-syntax-table-current)))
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

(declare-function nelisp-buffer-string "nelisp-stdlib-prelude" (&optional buffer))
(declare-function nelisp-buffer-p "nelisp-stdlib-prelude" (object))
(declare-function nelisp-buffer-narrow-start "nelisp-stdlib-prelude" (buffer))
(declare-function nelisp-buffer-narrow-end "nelisp-stdlib-prelude" (buffer))
(declare-function nelisp-buffer-syntax-edit-start "nelisp-stdlib-prelude" (buffer))
(declare-function nelisp--record-length "nelisp-stdlib-prelude" (record))
(declare-function nelisp--char-table-epoch "nelisp-stdlib-prelude" ())
(declare-function nelisp-syntax-table-properties-p
                  "nelisp-stdlib-prelude" (&optional include-overlays))
(declare-function nelisp--syntax-pending-propertize "nelisp-stdlib-prelude" ())
(declare-function nelisp--syntax-propertize-at "nelisp-stdlib-prelude" (pos))
(defvar nelisp--syntax-propertize-limit)
(defvar nelisp--syntax-plain-ascii)
(defvar nelisp--chartab-lisp-epoch)

(defvar emacs-syntax-table--parse-ascii-cache nil
  "Last [TABLE EPOCH ENTRIES] used by the partial parser.")

(defconst emacs-syntax-table--default-entry '(2)
  "Fallback descriptor for a character with no raw syntax entry.")

(defun emacs-syntax-table--parse-ascii-entries (table)
  "Return raw syntax descriptors of TABLE's ASCII characters.
Use the live conses so direct edits to a descriptor's code are visible."
  (let ((epoch (and (fboundp 'nelisp--char-table-epoch)
                    (+ nelisp--chartab-lisp-epoch (nelisp--char-table-epoch))))
        (cached emacs-syntax-table--parse-ascii-cache))
    (if (and epoch cached (eq (aref cached 0) table)
             (= (aref cached 1) epoch))
        (aref cached 2)
      (let* ((values (emacs-char-table-ascii-values table))
             (entries (or values (make-vector 128 nil))))
        (dotimes (ch 128)
          (let ((entry (if values (aref values ch)
                         (emacs-char-table-ref table ch))))
            (aset entries ch (if (consp entry) entry
                             emacs-syntax-table--default-entry))))
        (when epoch
          (setq emacs-syntax-table--parse-ascii-cache (vector table epoch entries)))
        entries))))

(defvar emacs-syntax-table--parse-descriptors nil
  "Raw descriptors whose codes contribute to cached parser states.")

(defun emacs-syntax-table--parse-entry-code (entry)
  "Return ENTRY's code, recording it if it can affect a checkpoint."
  (if (consp entry)
      (let ((code (car entry)))
        (when emacs-syntax-table--parse-descriptors
          (puthash entry code emacs-syntax-table--parse-descriptors))
        code)
    2))

(defun emacs-syntax-table--parse-code (table ascii ch property)
  "Return the syntax code of CH, with optional PROPERTY overriding TABLE."
  (cond
   ((and (consp property) (integerp (car property))
         (< (logand (car property) 255) 16))
    (car property))
   ((and property (emacs-char-table-p property))
    (emacs-syntax-table--parse-entry-code (emacs-char-table-ref property ch)))
   ((< ch 128) (car (aref ascii ch)))
   (t (emacs-syntax-table--parse-entry-code (emacs-char-table-ref table ch)))))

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
      'pending))))

(defun emacs-syntax-table--parse-ascii-run (region ascii next limit literal)
  "Return the end of the plain ASCII run starting at NEXT."
  (let (ch code)
    (if literal
        (while (and (< next limit)
                    (progn (setq ch (aref region next)) (< ch 128))
                    (< (car (aref ascii ch)) 7))
          (setq next (1+ next)))
      (while (and (< next limit)
                  (progn (setq ch (aref region next)) (< ch 128))
                  (progn (setq code (car (aref ascii ch)))
                         (or (eq code 2) (eq code 3) (eq code 6))))
        (setq next (1+ next)))))
  next)

(defun emacs-syntax-table--parse-non-ascii-code (table ch entries)
  "Read CH's live descriptor from TABLE or this interval's ENTRIES."
  (let ((entry (gethash ch entries)))
    (if entry (car entry)
      (setq entry (emacs-char-table-ref table ch))
      (puthash ch (if (consp entry) entry emacs-syntax-table--default-entry) entries)
      (emacs-syntax-table--parse-entry-code entry))))

(defun emacs-syntax-table--parse-comment-continuation
    (raw code pending start-pair incomment style scstart escape commentstop)
  "Return a comment continuation change, or nil to keep the current state."
  (let ((action (emacs-syntax-table--parse-comment-action
                 raw code pending start-pair incomment style)))
    (cond
     ((eq action 'end)
      (cond ((and (integerp incomment) (> incomment 1))
             (vector (1- incomment) style raw scstart nil nil nil))
            ((eq commentstop 'syntax-table) [nil nil 0 nil nil nil t])
            (t [nil nil 0 nil nil nil nil])))
     ((eq action 'nested) (vector (1+ incomment) style raw scstart nil nil nil))
     ((and (eq action 'escape) escape) (vector incomment style raw scstart t raw nil))
     ((eq action 'pending) (vector incomment style raw scstart nil raw nil)))))

(defun emacs-syntax-table--parse-comment-pair-p (first second)
  "Return non-nil when FIRST and SECOND start a two-character comment."
  (and (/= (logand first 65536) 0) (/= (logand second 131072) 0)))

(defun emacs-syntax-table--parse-comment-pair (raw pending open start)
  "Describe the two-character comment starting at START.
The first delimiter might already have opened a list in OPEN."
  (vector (and (= (logand pending 255) 4) open (= (car open) start))
          (emacs-syntax-table--parse-comment-style raw pending)
          (if (= (logand (logior raw pending) 4194304) 0) t 1)))

(defun emacs-syntax-table--parse-prefix-action (raw code tok-start stopbefore)
  "Determine whether a prefix ends the token or stops the parse."
  (cond ((and (>= raw 1048576) (/= (logand raw 1048576) 0)
              (not (and tok-start (memq code '(2 3 6 9 10)))))
         'end-token)
        ((and stopbefore
              (or (memq code '(4 7 15))
                  (and (not tok-start) (memq code '(2 3 9 10)))))
         'stop)))

(defun emacs-syntax-table--parse-interval
    (region ascii tbl syntax-property offset end n scan
     comment-escape targetdepth stopbefore commentstop)
  "Scan REGION through END in the current syntax interval, updating SCAN."
  (let ((i (aref scan 0))
        (depth (aref scan 1))
        (mindepth (aref scan 2))
        (open (aref scan 3))
        (instr (aref scan 4))
        (incomment (aref scan 5))
        (comment-style (aref scan 6))
        (afterq (aref scan 7))
        (last-sexp (aref scan 8))
        (last-start (aref scan 9))
        (scstart (aref scan 10))
        (tok-start (aref scan 11))
        (quoted-syntax (aref scan 12))
        (done (aref scan 13))
        non-ascii ch abs raw code pending start-pair special comment)
    (while (and (< i end) (not done))
      (setq abs (+ offset i))
      (setq ch (aref region i)
            raw (cond
                 (syntax-property
                  (emacs-syntax-table--parse-code tbl ascii ch syntax-property))
                 ((< ch 128) (car (aref ascii ch)))
                 (t
                  ;; The syntax table is stable throughout this interval.
                  ;; Retain the live cons, and record it for checkpoint
                  ;; validation the first time we see this character.
                  (unless non-ascii (setq non-ascii (make-hash-table :test 'eql)))
                  (emacs-syntax-table--parse-non-ascii-code tbl ch non-ascii)))
            code (logand raw 255)
            pending quoted-syntax
            quoted-syntax nil
            start-pair (and pending (emacs-syntax-table--parse-comment-pair-p pending raw)))
      (cond
       ((and afterq (or (not incomment) comment-escape))
        (setq afterq nil quoted-syntax nil)
        (unless (or instr incomment tok-start) (setq tok-start abs)))
       ((and (null syntax-property) (or instr incomment) (< raw 7))
        ;; ASCII characters in these classes cannot end the current
        ;; string or comment, and cannot start an escape or comment pair.
        (setq afterq nil)
        (setq i (1- (emacs-syntax-table--parse-ascii-run
                     region ascii (1+ i) end t))))
       (instr
        (cond
         ((memq code '(9 10)) (setq afterq t quoted-syntax raw))
         ((if (eq instr t) (= code 15) (and (= code 7) (eq ch instr)))
          (setq instr nil scstart nil last-sexp last-start)
          (setq done (eq commentstop 'syntax-table)))))
       (incomment
        ;; A trailing escape remains visible in the continuation.
        (setq afterq nil
              comment (emacs-syntax-table--parse-comment-continuation
                       raw code pending start-pair incomment comment-style scstart
                       (or comment-escape (= (1+ i) n)) commentstop))
        (when comment
          (setq incomment (aref comment 0) comment-style (aref comment 1)
                raw (aref comment 2) scstart (aref comment 3) afterq (aref comment 4)
                quoted-syntax (aref comment 5) done (aref comment 6))))
       (start-pair
        ;; syntax.c scan_sexps_forward looks ahead from a comment-start
        ;; first character, so an open paren that begins "{-" never
        ;; opened a list; undo the depth this scan gave it.
        (setq tok-start nil scstart (1- abs)
              comment (emacs-syntax-table--parse-comment-pair raw pending open scstart)
              comment-style (aref comment 1) incomment (aref comment 2))
        (when (aref comment 0)
          (setq depth (1- depth) open (cdr open)))
        (when commentstop (setq done t)))
       ((and (>= raw 0) (< raw 4) (not stopbefore))
        ;; Plain separators and word constituents carry no flags.  Resolve
        ;; them before checking the remaining syntax classes.
        (if (< raw 2)
            (progn
              (when (integerp tok-start)
                (setq last-sexp tok-start last-start tok-start))
              (setq tok-start nil))
          (unless tok-start (setq tok-start abs))
          (when (null syntax-property)
            (setq i (1- (emacs-syntax-table--parse-ascii-run
                         region ascii (1+ i) end nil))))))
       ((and (or stopbefore (>= raw 1048576))
             (setq special (emacs-syntax-table--parse-prefix-action
                            raw code tok-start stopbefore)))
        (if (eq special 'stop)
            (setq done abs quoted-syntax pending)
          (when (integerp tok-start)
            (setq last-sexp tok-start last-start tok-start))
          (setq tok-start nil)))
       (t
        (cond
         ((memq code '(9 10))
          (setq afterq t quoted-syntax raw)
          (unless tok-start (setq tok-start abs)))
         ((memq code '(4 5))
          (if (= code 4)
              (setq depth (1+ depth) open (cons abs open)
                    last-sexp nil last-start nil tok-start nil)
            (when (integerp tok-start) (setq last-start tok-start))
            (setq tok-start nil depth (1- depth))
            (when (< depth mindepth) (setq mindepth depth))
            (setq last-start (or (car open) last-start)
                  last-sexp last-start open (cdr open)))
          (setq done (and targetdepth (= depth targetdepth))))
         ((memq code '(2 3))
          (unless tok-start (setq tok-start abs))
          (when (and (null syntax-property) (< raw 16))
            (setq i (1- (emacs-syntax-table--parse-ascii-run
                         region ascii (1+ i) end nil)))))
         ((and (= code 6) tok-start))
         (t
          (when (integerp tok-start) (setq last-sexp tok-start last-start tok-start))
          (setq tok-start nil)
          (cond
           ((memq code '(7 15))
            (setq instr (if (= code 15) t ch) scstart abs last-start abs
                  done (eq commentstop 'syntax-table)))
           ((memq code '(11 14))
            (setq incomment (if (and (= code 11) (/= (logand raw 4194304) 0)) 1 t)
                  comment-style (if (= code 14) 'syntax-table
                                  (emacs-syntax-table--parse-comment-style raw 0))
                  scstart abs)
            (when commentstop (setq done t))))))))
      (when (and (>= raw 65536) (not done) (not incomment) (not afterq)
                 (not start-pair) (/= (logand raw 327680) 0))
        (setq quoted-syntax raw))
      (unless done (setq i (1+ i))))
    (vector i depth mindepth open instr incomment comment-style afterq
            last-sexp last-start scstart tok-start quoted-syntax
            (if (eq done t) (1+ abs) done))))

(defvar emacs-syntax-table--parse-prefix-cache nil
  "The latest buffer and its syntax inputs, checkpoints, and shared parse intervals.")

(defconst emacs-syntax-table--parse-chunk-size 2048
  "Number of characters in each aligned interval of the parser cache.")

(defun emacs-syntax-table--invalidate-parse-checkpoints (contexts chunks start)
  "Drop checkpoints in CONTEXTS and CHUNKS at or after START."
  (dolist (context contexts)
    (let ((entries (aref (cdr context) 0)))
      (dotimes (i (length entries))
        (let ((entry (aref entries i)))
          (when (and entry (>= (aref entry 0) start))
            (aset entries i nil))))))
  (when (and (aref chunks 0) (>= (aref chunks 1) start))
    (let ((entries (aref chunks 0)))
      (dotimes (i (length entries))
        (let ((entry (aref entries i)))
          (when (and entry (>= (aref (cdr entry) 0) start))
            (aset entries i nil)))))
    (aset chunks 1 (1- start))))

(defun emacs-syntax-table--parse-ascii-snapshot (ascii)
  "Snapshot the code of each distinct descriptor in ASCII.
The table epoch tracks replacements.  This snapshot tracks changes to the
live conses, including changes made through `setcar'."
  (let (descriptors)
    (dotimes (ch (length ascii))
      (let ((descriptor (aref ascii ch)))
        (unless (memq descriptor descriptors)
          (push descriptor descriptors))))
    ;; The parser only accepts integer codes.  Keep the snapshot scalar
    ;; so comparison cannot traverse an arbitrary code or matching value.
    (cons descriptors
          (mapcar (lambda (entry)
                    (let ((code (car entry))) (and (integerp code) code)))
                  descriptors))))

(defun emacs-syntax-table--parse-descriptors-unchanged-p (properties)
  "Return non-nil if the tracked syntax descriptors still have their original codes."
  (or (= (hash-table-count properties) 0)
      (catch 'changed
        (maphash (lambda (descriptor code)
                   (unless (eq (car descriptor) code) (throw 'changed nil)))
                 properties)
        t)))

(defun emacs-syntax-table--parse-checkpoints (buffer tbl ascii lookup escape initial)
  "Return valid checkpoints from INITIAL in BUFFER using TBL."
  (let* ((epoch (aref emacs-syntax-table--parse-ascii-cache 1))
         (lo (nelisp-buffer-narrow-start buffer))
         (hi (nelisp-buffer-narrow-end buffer))
         (cache (and (= (length emacs-syntax-table--parse-prefix-cache) 11)
                     emacs-syntax-table--parse-prefix-cache))
         (owner (and cache (aref cache 0)))
         (snapshot (and cache (aref cache 9)))
         (change (nelisp-buffer-syntax-edit-start buffer)))
    (if (and (integerp change) (eq owner buffer) (eq (aref cache 1) tbl)
             (= (aref cache 2) epoch) (eql (aref cache 3) lo)
             (eql (aref cache 4) hi) (eq (aref cache 5) escape)
             (eq (aref cache 7) lookup)
             (equal (cdr snapshot) (mapcar #'car (car snapshot)))
             (emacs-syntax-table--parse-descriptors-unchanged-p (aref cache 8)))
        ;; A two-character comment delimiter can inspect the following
        ;; character.  Keep only checkpoints strictly before that window.
        (when (< change most-positive-fixnum)
          (emacs-syntax-table--invalidate-parse-checkpoints
           (aref cache 6) (aref cache 10) (- change 2)))
      (when (and owner (not (eq owner buffer)))
        (setf (nelisp-buffer-syntax-edit-start owner) nil))
      (setq cache (vector buffer tbl epoch lo hi escape nil lookup
                          (make-hash-table :test 'eq :weakness 'key)
                          (emacs-syntax-table--parse-ascii-snapshot ascii)
                          (vector nil -1))
            emacs-syntax-table--parse-prefix-cache cache))
    (unless (eq change most-positive-fixnum)
      (setf (nelisp-buffer-syntax-edit-start buffer) most-positive-fixnum))
    (let* ((contexts (aref cache 6))
           (checkpoints (cdr (assoc initial contexts))))
      (unless checkpoints
        (setq checkpoints (vector (make-vector 8 nil) 0
                                  (aref cache 8) (aref cache 10))
              contexts (cons (cons initial checkpoints) contexts))
        (let ((last (nthcdr 3 contexts)))
          (when last (setcdr last nil)))
        (aset cache 6 contexts))
      checkpoints)))

(defun emacs-syntax-table--parse-checkpoint-before (cache n)
  "Return the closest parser checkpoint in CACHE at or before index N."
  (let ((entries (aref cache 0))
        (best nil))
    (dotimes (i (length entries))
      (let ((entry (aref entries i)))
        (when (and entry (<= (aref entry 0) n)
                   (or (null best) (> (aref entry 0) (aref best 0))))
          (setq best entry))))
    best))

(defun emacs-syntax-table--record-parse-checkpoint (cache checkpoint)
  "Record raw parser CHECKPOINT in the bounded CACHE."
  (let ((entries (aref cache 0))
        (slot (aref cache 1)))
    (aset entries slot checkpoint)
    (aset cache 1 (% (1+ slot) (length entries)))))

(defun emacs-syntax-table--parse-initial-state (index state)
  "Decode a public parser STATE for a scan beginning at INDEX."
  (let ((depth (if (integerp (nth 0 state)) (nth 0 state) 0))
        (instr (nth 3 state))
        (afterq (nth 5 state))
        (quoted-syntax (nth 10 state)))
    (vector index depth depth (reverse (nth 9 state)) instr (nth 4 state)
            (nth 7 state) afterq nil nil (nth 8 state)
            (and afterq (not instr) 'continuation)
            (and (integerp quoted-syntax) quoted-syntax) nil)))

(defun emacs-syntax-table--parse-result (scan end buffer)
  "Finish SCAN at END and return the public parser state for BUFFER."
  (let* ((tok-start (aref scan 11))
         (stop-pos (or (aref scan 13) end))
         (last-sexp (if (and (integerp tok-start)
                             (not (or (aref scan 4) (aref scan 5)
                                      (aref scan 7) (aref scan 13))))
                        tok-start
                      (aref scan 8))))
    (if buffer
        (let ((nelisp-ec--current-buffer buffer)) (nelisp-ec-goto-char stop-pos))
      (goto-char stop-pos))
    (list (aref scan 1) (car (aref scan 3)) last-sexp (aref scan 4)
          (aref scan 5) (aref scan 7) (aref scan 2) (aref scan 6)
          (aref scan 10) (reverse (aref scan 3)) (aref scan 12))))

(defun emacs-syntax-table--validate-parse-range (from to buffer state targetdepth)
  "Check normalized parse positions and continuation arguments for BUFFER."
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
      (signal 'args-out-of-range (list (or buffer (current-buffer)) from to)))))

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
  (emacs-syntax-table--validate-parse-range from to buffer state targetdepth)
  (let* ((tbl (or table (emacs-syntax-table-current)))
         (native (and (null buffer) (fboundp 'nelisp-buffer-p)
                      (nelisp-buffer-p (current-buffer)) (current-buffer)))
         (span (- (max from to) from))
         (cached (and native (nelisp-buffer-tcache native)))
         ;; Small snapshots can serve both the parser and later searches.
         ;; Use pages for short scans in buffers above 32,768 characters.
         (paged (and native (or commentstop (<= span 128))
                     (> (nelisp-buffer-len native) 32768)
                     (not (and cached (= (car cached) (nelisp-buffer-tick native))))))
         (text (and native (not paged) (nelisp-buffer-string native)))
         (region (or text
                     (unless paged
                       (if buffer
                           (let ((nelisp-ec--current-buffer buffer))
                             (nelisp-ec-buffer-substring from (max from to)))
                         (buffer-substring-no-properties from (max from to))))))
         (i (if native (1- from) 0))
         (n (+ i span))
         (offset (- from i))
         (page-start 0)
         (page-end (if paged i n))
         (page-offset offset)
         (page-limit n)
         (nelisp--syntax-propertize-limit
          (and native (fboundp 'nelisp--syntax-pending-propertize)
               (nelisp--syntax-pending-propertize)))
         ;; A comment-stop scan reads syntax properties only in the intervals
         ;; it visits.  The whole-buffer check also determines cache eligibility
         ;; for ordinary parse requests.
         (parse-sexp-lookup-properties
          (and parse-sexp-lookup-properties
               (or commentstop buffer
                   (not (fboundp 'nelisp-syntax-table-properties-p))
                   (nelisp-syntax-table-properties-p))))
         (propertize-end (if nelisp--syntax-propertize-limit
                             (min n (- nelisp--syntax-propertize-limit offset))
                           n))
         (property-end (if parse-sexp-lookup-properties i propertize-end))
         syntax-property
         (ascii (emacs-syntax-table--parse-ascii-entries tbl))
         (comment-escape (bound-and-true-p comment-end-can-be-escaped))
         (scan (emacs-syntax-table--parse-initial-state i state))
         ;; Keep the raw initial state as part of the key.  This also lets
         ;; syntax-ppss reuse scans from one of its later checkpoints.
         (cache (and text (> (- n i) 128)
                     emacs-syntax-table--parse-ascii-cache
                     (>= (nelisp--record-length (current-buffer)) 21)
                     (not (or targetdepth stopbefore commentstop))
                     (not (memq parse-sexp-lookup-properties '(category defaults)))
                     (or (null nelisp--syntax-propertize-limit)
                         (>= nelisp--syntax-propertize-limit to))
                     (emacs-syntax-table--parse-checkpoints
                      (current-buffer) tbl ascii parse-sexp-lookup-properties
                      comment-escape scan)))
         (checkpoint (and cache (emacs-syntax-table--parse-checkpoint-before cache n)))
         (emacs-syntax-table--parse-descriptors (and cache (aref cache 2)))
         ;; Smaller buffers often need repeated scans within one large
         ;; interval, such as when propertizing short strings.
         (chunk-size (and cache (if (<= (length text) 4096) 128
                                  emacs-syntax-table--parse-chunk-size)))
         (chunks (and chunk-size (> span (* 2 chunk-size)) (aref cache 3)))
         ;; CHUNKS contains the shared entries and their highest end
         ;; position. Small scans only use the per-context checkpoints.
         (chunk-entries (and chunks (or (aref chunks 0)
                                        (aset chunks 0 (make-vector 64 nil)))))
         (chunk-end n)
         chunk-start chunk-slot abs)
    (when checkpoint
      (setq scan checkpoint i (aref checkpoint 0)))
    (when chunks
      (setq chunk-end (min n (* chunk-size (ceiling i chunk-size)))))
    (while (and (< i n) (not (aref scan 13)))
      (let (reused)
        (when (and chunks (= i chunk-end))
          (setq chunk-end (min n (+ i chunk-size)))
          ;; The final character can have cutoff-dependent escape state.
          (when (< chunk-end n)
            (setq chunk-slot (% (/ i chunk-size) (length chunk-entries)))
            (let ((entry (aref chunk-entries chunk-slot)))
              ;; Different FROM positions may reach this boundary with
              ;; the same full continuation, including minimum depth.
              (if (and entry (= chunk-end (aref (cdr entry) 0))
                       (equal scan (car entry)))
                  (setq scan (cdr entry) i chunk-end reused t)
                (setq chunk-start scan)))))
        (unless reused
          (setq abs (+ offset i))
          (when (>= i property-end)
            (when (>= i propertize-end)
              (nelisp--syntax-propertize-at abs)
              (setq ascii (emacs-syntax-table--parse-ascii-entries tbl)
                    propertize-end
                    (if nelisp--syntax-propertize-limit
                        (min n (- nelisp--syntax-propertize-limit offset))
                      n)))
            ;; An effective syntax property is constant within a text-property
            ;; interval.  The propertizer can change it at the next boundary.
            (let ((limit (+ offset propertize-end)))
              (setq syntax-property
                    (and parse-sexp-lookup-properties
                         (if buffer
                             (emacs-buffer-get-text-property abs 'syntax-table buffer)
                           (get-text-property abs 'syntax-table)))
                    property-end
                    (if parse-sexp-lookup-properties
                        (- (if buffer
                               (emacs-buffer-next-property-change abs buffer limit)
                             (next-property-change abs nil limit))
                           offset)
                      propertize-end))))
          (when (and emacs-syntax-table--parse-descriptors (consp syntax-property))
            (puthash syntax-property (car syntax-property)
                     emacs-syntax-table--parse-descriptors))
          ;; The interval core sees page-relative indices.  Its continuation
          ;; and property positions still refer to the full buffer.
          (when paged
            (when (>= i page-end)
              (setq page-start i
                    page-end (min n (+ i 2048))
                    page-offset (+ offset page-start)
                    page-limit (- n page-start)
                    region (nelisp-buffer-substring page-offset (+ offset page-end) native)))
            (aset scan 0 (- i page-start)))
          (setq scan (emacs-syntax-table--parse-interval
                      region ascii tbl syntax-property page-offset
                      (- (min property-end page-end chunk-end) page-start) page-limit
                      scan comment-escape targetdepth stopbefore commentstop)
                i (+ page-start (aref scan 0)))
          (when paged (aset scan 0 i))
          (when (and chunk-start (= i chunk-end))
            (aset chunk-entries chunk-slot (cons chunk-start scan))
            (when (> i (aref chunks 1)) (aset chunks 1 i))
            (setq chunk-start nil)))))
    ;; In an escaped or pending two-character construct, the cutoff itself
    ;; can affect the continuation.  Leave those positions out of the cache.
    (when (and cache (not (eq checkpoint scan))
               (not (or (aref scan 7) (aref scan 12))))
      (emacs-syntax-table--record-parse-checkpoint cache scan))
    (emacs-syntax-table--parse-result scan (max from to) buffer)))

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

(defun emacs-syntax-table--skip-comment (pos limit start &optional backward)
  "Scan the comment START at POS; return (END . COMPLETE).
BACKWARD supplies the target point for GNU's backward fence matching."
  (let ((cursor (+ pos (car start))) (depth 1) (style (nth 1 start))
        (nested (nth 2 start)))
    (while (and (< cursor limit) (> depth 0))
      (let* ((quoted-fence
              (and backward (eq style 'syntax-table)
                   (/= (1+ cursor) backward)
                   (emacs-syntax-table--quoted-at-p cursor)))
             (end (and (not quoted-fence)
                       (emacs-syntax-table--comment-end cursor limit style)))
             (inner (and nested
                         (emacs-syntax-table--comment-start cursor limit))))
        (cond
         (end (setq depth (1- depth) cursor (+ cursor end)))
         ((and inner (eq style (nth 1 inner)) (nth 2 inner))
          (setq depth (1+ depth) cursor (+ cursor (car inner))))
         (t (setq cursor (1+ cursor))))))
    (cons cursor (= depth 0))))

(declare-function nelisp--forward-comment-1 nil (buf hi pos &optional table))

(declare-function nelisp--cc03-escaped-p nil (text pos lo table))
(declare-function nelisp--syntax-prepare-comment-cache nil ())

(defvar emacs-syntax-table--comment-before-memo
  (and emacs-syntax-table--native-buffers
       (fboundp 'nelisp--syntax-comment-before)
       (symbol-function 'nelisp--syntax-comment-before))
  "The bootstrap scanner's memo for mixed, nested, and fenced comments.")

(defun emacs-syntax-table--backward-code (table ascii text pos)
  "Return the raw syntax at POS in TEXT for a native backward scan."
  (emacs-syntax-table--parse-code
   table ascii (aref text (1- pos))
   (and parse-sexp-lookup-properties (get-text-property pos 'syntax-table))))

(defun emacs-syntax-table--line-comment-before (table ascii text from lo hi)
  "Return the unstyled comment start before newline FROM.
Return nil when there is no comment and `:fallback' for mixed delimiters."
  (let ((cursor from) (property-start from) property start quote mixed done)
    (while (and (> cursor lo) (not done))
      (setq cursor (1- cursor))
      ;; Check every property boundary so category and alias changes are
      ;; visible as well as explicit `syntax-table' changes.
      (when (and parse-sexp-lookup-properties (< cursor property-start))
        (setq property (get-text-property cursor 'syntax-table)
              property-start (or (previous-property-change (1+ cursor) nil lo) lo)))
      (let* ((ch (aref text (1- cursor)))
             (raw (if (and (null property) (< ch 128))
                      (car (aref ascii ch))
                    (emacs-syntax-table--parse-code table ascii ch property))))
        (cond
         ((= raw 12) (setq done t))
         ((or (>= raw 65536) (= raw 14)) (setq start :fallback done t))
         ((= raw 11)
          (unless (nelisp--cc03-escaped-p text cursor lo table)
            (if (or quote mixed)
                ;; Use the checkpointed parse state to resolve ambiguous
                ;; quotes before resorting to the forward comment memo.
                (let* ((state (save-excursion
                                (emacs-syntax-table-parse-partial-sexp
                                 lo from nil table)))
                       (comment (nth 4 state))
                       (begin (nth 8 state)))
                  (setq start
                        (cond
                         ((null comment) nil)
                         ((and (eq comment t) (null (nth 7 state))
                               (= (emacs-syntax-table--backward-code
                                   table ascii text begin)
                                  11))
                          begin)
                         (t
                          (nelisp--syntax-prepare-comment-cache)
                          (funcall emacs-syntax-table--comment-before-memo
                                   table text lo hi (1+ from))))
                        done t))
              (setq start cursor))))
         ((and (memq raw '(7 15))
               (not (nelisp--cc03-escaped-p text cursor lo table)))
          (let ((delimiter (if (= raw 15) t (aref text (1- cursor)))))
            (cond ((null quote) (setq quote delimiter))
                  ((eq quote delimiter) (setq quote nil))
                  (t (setq mixed t))))))))
    start))

(defun emacs-syntax-table--comment-before (table text lo hi pos)
  "Find the comment ending at POS in TEXT, as in backward comment motion."
  (let* ((from (1- pos))
         (character (and (>= from lo) (aref text (1- from))))
         (entry (and (< pos hi) nelisp--syntax-plain-ascii character (< character 128)
                     (aref nelisp--syntax-plain-ascii character)))
         (raw (and (consp entry) (car entry)))
         (start :fallback))
    ;; Before HI, a comment must end with an explicit delimiter.
    (unless (and (integerp raw) (not (memq (logand raw 255) '(12 14)))
                 (= (logand raw 524288) 0))
      (when (and (eq character ?\n)
                 (not (bound-and-true-p comment-end-can-be-escaped))
                 (or (null nelisp--syntax-propertize-limit)
                     (< from nelisp--syntax-propertize-limit)))
        (let ((ascii (emacs-syntax-table--parse-ascii-entries table)))
          (when (= (emacs-syntax-table--backward-code table ascii text from) 12)
            (setq start (emacs-syntax-table--line-comment-before table ascii text from lo hi)))))
      (if (eq start :fallback)
          (funcall emacs-syntax-table--comment-before-memo table text lo hi pos)
        start))))

(when emacs-syntax-table--comment-before-memo
  (defalias 'nelisp--syntax-comment-before #'emacs-syntax-table--comment-before))

(defun emacs-syntax-table--backward-comment-1 (table ascii text pos lo hi)
  "Skip whitespace and one plain line comment backward from POS.
Return (POSITION . FOUND), or nil when a complex delimiter needs scanning."
  (let (start done)
    (while (and (> pos lo) (not done))
      (let* ((at (1- pos))
             (ch (aref text (1- at)))
             (raw (emacs-syntax-table--backward-code table ascii text at))
             (code (logand raw 255)))
        (cond
         ((and (= ch ?\n) (= raw 12))
          (setq start (emacs-syntax-table--line-comment-before table ascii text at lo hi))
          (if start (setq done t) (setq pos at)))
         ((or (memq code '(12 14)) (/= (logand raw 524288) 0))
          (setq start :fallback done t))
         ((and (= code 0) (not (nelisp--cc03-escaped-p text at lo table)))
          (setq pos at))
         (t (setq done t)))))
    (unless (eq start :fallback)
      (cons (or start pos) (and start t)))))

(defun emacs-syntax-table--backward-comment-complex (pos lo hi)
  "Scan a complex comment backward from POS within LO and HI."
  ;; GNU backward motion can begin inside a string or a nested comment.
  ;; Check the possible terminators, ignoring quoted delimiters.
  (let ((right pos) (cursor lo) candidate)
    (while (and (> pos lo)
                (memq (logand (emacs-syntax-table--entry-at (1- pos)) 255)
                      '(0 12))
                (or (= (logand (emacs-syntax-table--entry-at (1- pos)) 255) 12)
                    (not (emacs-syntax-table--quoted-at-p (1- pos)))))
      (setq pos (1- pos)))
    (while (< cursor right)
      (let ((start (emacs-syntax-table--comment-start cursor hi))
            (code (logand (emacs-syntax-table--entry-at cursor) 255)))
        (cond
         (start
          (let ((result (emacs-syntax-table--skip-comment cursor hi start right)))
            (when (and (cdr result) (>= (car result) pos)
                       (<= (car result) right)
                       (not (and (>= (- (car result) 2) cursor)
                                 (eq (emacs-syntax-table--comment-end
                                      (- (car result) 2) hi (nth 1 start)) 2)
                                 (emacs-syntax-table--quoted-at-p
                                  (- (car result) 2)))))
              (setq candidate cursor))
            (setq cursor (if (or (not (cdr result)) (> (car result) right))
                             (1+ cursor) (car result)))))
         ((memq code '(9 10)) (setq cursor (+ cursor 2)))
         ((memq code '(7 15))
          (let ((end (1+ cursor)) (fence (char-after cursor)))
            (while (and (< end right)
                        (not (if (= code 15)
                                 (= (logand (emacs-syntax-table--entry-at end) 255) 15)
                               (eq (char-after end) fence))))
              (setq end (+ end
                           (if (memq (logand (emacs-syntax-table--entry-at end) 255)
                                     '(9 10)) 2 1))))
            (setq cursor (if (< end right) (1+ end) (1+ cursor)))))
         (t (setq cursor (1+ cursor))))))
    (cons (or candidate pos) (and candidate t))))

(defun emacs-syntax-table-forward-comment (count)
  "Skip COUNT comments in the current buffer, returning t on completion.
Use the current syntax table, including paired, fenced, styled and nested
comments.  Whitespace is skipped only while looking for the next comment."
  (unless (integerp count)
    (signal 'wrong-type-argument (list 'fixnump count)))
  (let* ((remaining (abs count)) (pos (point)) (lo (point-min))
         (hi (point-max)) (done nil)
         (buffer (and (/= count 0) (fboundp 'nelisp--forward-comment-1)
                      (fboundp 'nelisp-buffer-p)
                      (nelisp-buffer-p (current-buffer)) (current-buffer)))
         (table (and buffer (emacs-syntax-table-current)))
         (text (and buffer (< count 0) (nelisp-buffer-string buffer)))
         (propertize (and text (> pos lo)
                          (let ((limit (nelisp--syntax-pending-propertize)))
                            (and limit (< limit pos)))))
         (parse-sexp-lookup-properties
          (and parse-sexp-lookup-properties
               (or propertize (not buffer) (nelisp-syntax-table-properties-p))))
         (nelisp--syntax-plain-ascii nil)
         (nelisp--syntax-propertize-limit nil)
         ascii)
    (when propertize
      (nelisp--syntax-propertize-at (1- pos))
      (setq table (emacs-syntax-table-current)
            nelisp--syntax-propertize-limit nil))
    (when (and text (not (bound-and-true-p comment-end-can-be-escaped)))
      (setq ascii (emacs-syntax-table--parse-ascii-entries table)))
    (while (and (> remaining 0) (not done))
      (if (>= count 0)
          (let ((result
                 (if buffer
                     (nelisp--forward-comment-1 buffer hi pos table)
                   (while (and (< pos hi)
                               (memq (logand (emacs-syntax-table--entry-at pos) 255)
                                     '(0 12)))
                     (setq pos (1+ pos)))
                   (let ((start (emacs-syntax-table--comment-start pos hi)))
                     (when start (emacs-syntax-table--skip-comment pos hi start))))))
            (when result (setq pos (car result)))
            (if (cdr result) (setq remaining (1- remaining))
              (setq done t)))
        (let ((result (or (and ascii
                               (emacs-syntax-table--backward-comment-1
                                table ascii text pos lo hi))
                          (emacs-syntax-table--backward-comment-complex pos lo hi))))
          (setq pos (car result))
          (if (cdr result) (setq remaining (1- remaining))
            (setq done t)))))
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

(when (emacs-syntax-table--install-function-p 'char-syntax)
  (defun char-syntax (char)
    "Return the syntax class designator character for CHAR (current table)."
    (if (and (integerp char) (<= 0 char) (< char 128)
             emacs-char-table--fast-aref-p)
        ;; The native bridge uses the live buffer-local variable cell.
        (let* ((table (or emacs-syntax-table--current
                          emacs-syntax-table--buffer-local
                          emacs-syntax-table--standard-char-table
                          (emacs-syntax-table-standard)))
               (entry (aref table char))
               (code (if (consp entry) (car entry)
                       (if (integerp entry) entry 0))))
          (aref emacs-syntax-table--code-designators (logand code 255)))
      (emacs-syntax-table-char-syntax char))))

(defvar emacs-syntax-table--char-syntax-def nil
  "The `char-syntax' this file installed, also used by string casing.")

(defun emacs-syntax-table--publish-char-syntax ()
  "Publish the active syntax provider to the fixed char-syntax opcode."
  (let* ((implementation (symbol-function 'char-syntax))
         (provider (and (boundp 'nelisp--bytecode-lisp-providers)
                        (assq 'char-syntax nelisp--bytecode-lisp-providers))))
    (setq emacs-syntax-table--char-syntax-def implementation)
    ;; As with the fixed buffer editing opcodes, subsequent rebinding of
    ;; the public name does not change which function the opcode calls.
    (when provider
      (setcdr provider implementation)
      (fset 'nelisp--bytecode-char-syntax implementation))))

(when (emacs-syntax-table--standalone-p)
  (emacs-syntax-table--publish-char-syntax))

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
  (defalias 'syntax-table #'emacs-syntax-table-current))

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
;; syntax.c `skip_syntaxes' over the same buffer text string, resolving the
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
(declare-function nelisp-syntax-table-properties-p nil (&optional include-overlays))

(defun emacs-syntax-table--skip-syntaxes (forward syntax limit)
  "GNU `skip_syntaxes': skip classes in SYNTAX from point, return the distance."
  (unless (stringp syntax)
    (signal 'wrong-type-argument (list 'stringp syntax)))
  (let ((lo (point-min)) (hi (point-max)) (start (point)))
    (cond ((null limit) (setq limit (if forward hi lo)))
          ((markerp limit)
           (setq limit (or (marker-position limit)
                           (signal 'error '("Marker does not point anywhere")))))
          ((not (integerp limit))
           (signal 'wrong-type-argument (list 'integer-or-marker-p limit))))
    (setq limit (max lo (min hi limit)))
    (if (if forward (>= start limit) (<= start limit))
        0
      (let* ((map (emacs-syntax-table--skip-fastmap syntax))
            (table (emacs-syntax-table-current))
            (buffer (and (fboundp 'nelisp-buffer-p) (current-buffer)))
            (text (and buffer (nelisp-buffer-p buffer) (nelisp-buffer-string buffer)))
            (plsp (and (boundp 'parse-sexp-lookup-properties)
                       parse-sexp-lookup-properties
                       (or (not text)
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
                          (setq c (if text (aref text (1- pos)) (char-after pos)))
                          (setq e (cond (plsp (emacs-syntax-table--skip-prop-entry table pos c))
                                          ((and ascii (< c 128)) (aref ascii c))
                                          (t (aref table c))))
                          (aref map (if (consp e) (logand (car e) 255) 0))))
              (setq pos (1+ pos)))
          (while (and (> pos limit)
                      (progn
                        (setq c (if text (aref text (- pos 2)) (char-after (1- pos))))
                        (setq e (cond (plsp (emacs-syntax-table--skip-prop-entry table (1- pos) c))
                                        ((and ascii (< c 128)) (aref ascii c))
                                        (t (aref table c))))
                        (aref map (if (consp e) (logand (car e) 255) 0))))
            (setq pos (1- pos))))
        (goto-char pos)
        (- pos start)))))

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
    (emacs-syntax-table--skip-syntaxes t syntax limit))
  (defun skip-syntax-backward (syntax &optional limit)
    "Move backward across chars in syntax classes SYNTAX, stopping at LIMIT.
If SYNTAX starts with ^, skip classes absent from the rest of SYNTAX.
Return the distance traveled, either zero or negative."
    (emacs-syntax-table--skip-syntaxes nil syntax limit)))

(provide 'emacs-syntax-table)

;;; emacs-syntax-table.el ends here

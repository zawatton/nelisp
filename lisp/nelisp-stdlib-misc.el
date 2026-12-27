;;; nelisp-stdlib-misc.el --- Sweep 10 misc builtins  -*- lexical-binding: t; byte-compile-warnings: (not redefine); -*-

;; Compile-time hints for runtime-provided names (no-ops when evaluated).
(declare-function \(setf\ nelisp-buffer-before-gap\) "ext:nelisp-runtime")
(declare-function \(setf\ nelisp-buffer-blen\) "ext:nelisp-runtime")
(declare-function \(setf\ nelisp-buffer-len\) "ext:nelisp-runtime")
(declare-function \(setf\ nelisp-buffer-modified\) "ext:nelisp-runtime")
(declare-function \(setf\ nelisp-marker-position\) "ext:nelisp-runtime")
(declare-function nelisp--check-string "ext:nelisp-runtime")
(declare-function nelisp--check-symbol "ext:nelisp-runtime")
(declare-function nelisp--hash-pairs "ext:nelisp-runtime")
(declare-function nelisp--hook-list-p "ext:nelisp-runtime")
(declare-function nelisp--intern-lookup "ext:nelisp-runtime")
(declare-function nelisp--make-record "ext:nelisp-runtime")
(declare-function nelisp--plist-p "ext:nelisp-runtime")
(declare-function nelisp--prn-to-string "ext:nelisp-runtime")
(declare-function nelisp--record-length "ext:nelisp-runtime")
(declare-function nelisp--record-ref "ext:nelisp-runtime")
(declare-function nelisp--record-type "ext:nelisp-runtime")
(declare-function nelisp--run-hook-call "ext:nelisp-runtime")
(declare-function nelisp--run-hook-value "ext:nelisp-runtime")
(declare-function nelisp--syscall-readdir "ext:nelisp-runtime")
(declare-function nelisp--syscall-stat "ext:nelisp-runtime")
(declare-function nelisp--write-stderr-line "ext:nelisp-runtime")
(declare-function nelisp--write-stdout-bytes "ext:nelisp-runtime")
(declare-function nelisp-buffer--bump-tick "ext:nelisp-runtime")
(declare-function nelisp-buffer--settle "ext:nelisp-runtime")
(declare-function nelisp-buffer-blen "ext:nelisp-runtime")
(declare-function nelisp-buffer-len "ext:nelisp-runtime")
(declare-function nl-write-file "ext:nelisp-runtime")
(declare-function nelisp--lh-req "ext:nelisp-standalone-build" (feature))
(declare-function nelisp--gc-pressure "ext:nelisp-runtime" ())

(defvar nelisp--tp-string-properties)

(defun list (&rest args) args)

;; string-prefix-p moved to nelisp-stdlib-plist-str.el (Rust-min
;; 2026-05-06): the old impl ignored the IGNORE-CASE arg; the new
;; one routes through `compare-strings' for proper case-fold
;; comparison.

(defun nelisp--number-to-string-float (n)
  "Return a compact decimal rendering for finite float N.
This is a small standalone fallback for `%s' / `prin1-to-string'
paths that reach `number-to-string' before the native float-format
trampoline is available."
  (cond
   ((< n 0) (concat "-" (nelisp--number-to-string-float (- n))))
   (t
    (let* ((whole (truncate n))
           (frac (- n whole))
           (digits nil)
           (i 0))
      (while (and (< i 6) (not (= frac 0.0)))
        (setq frac (* frac 10.0))
        (let ((digit (truncate frac)))
          (setq digits (cons (+ ?0 digit) digits))
          (setq frac (- frac digit)))
        (setq i (1+ i)))
      (if (null digits)
          (concat (format "%d" whole) ".0")
        (concat (format "%d" whole) "." (concat (nreverse digits))))))))

(defun number-to-string (n)
  (cond
   ((integerp n) (format "%d" n))
   ((floatp n) (nelisp--number-to-string-float n))
   (t (signal 'wrong-type-argument (list 'numberp n)))))

;; Rust-min batch 6f (2026-05-06): `keywordp' checks symbol type, a colon
;; prefix, and intern-table identity without native Sexp-internal logic.
(defun keywordp (x)
  (and (symbolp x)
       (let ((n (symbol-name x)))
         (and (> (length n) 0) (eq (aref n 0) ?:)
              (eq (intern-soft n) x)))))

;; Rust-min batch 6g (2026-05-06): `copy-sequence' partial migration.
;; cons / nil paths handled in elisp; other types (str / mutstr /
;; vector / atoms) return the input unchanged.  This drops the
;; previous Rust impl's fresh-cell semantics for Sexp::Str and
;; Sexp::MutStr (= they used to clone the underlying String); a
;; codebase grep for `(aset (copy-sequence ...))' returned 0 hits,
;; so no caller depends on that.  Vectors already shared their
;; underlying Vec via Rc clone, so behaviour is unchanged.
;; Improper list (= non-nil non-cons tail) signals
;; `wrong-type-argument' to match the previous list_elements path.
;; Kept in step with scripts/nelisp-stdlib-prelude.el, the copy the
;; standalone runs; `make ns-gate' reports any drift.
(defun copy-sequence (seq)
  "Return a copy of SEQ.  Doc 22 A4: strings and vectors are copied into a
FRESH buffer (the old `(t seq)' arm returned the same object, so a following
`aset' mutated the original / a string literal)."
  (cond
   ((null seq) nil)
   ((consp seq)
    (let ((acc nil) (cur seq))
      (while (consp cur)
        (setq acc (cons (car cur) acc))
        (setq cur (cdr cur)))
      (when cur
        (signal 'wrong-type-argument (list 'list seq)))
      (nreverse acc)))
   ((stringp seq) (concat seq))
   ;; Records are sequences in host Emacs.  The standalone record length
   ;; includes the type tag, while `nelisp--record-ref' indexes payload
   ;; slots, so copy only the length minus that tag.
   ((and (fboundp 'recordp) (recordp seq)
         ;; A marker, buffer or overlay is a record here, not a sequence.
         (not (markerp seq)) (not (bufferp seq))
         (not (and (fboundp 'overlayp) (overlayp seq))))
    (let ((i 0) (n (1- (nelisp--record-length seq))) (slots nil))
      (while (< i n)
        (setq slots (cons (nelisp--record-ref seq i) slots)
              i (1+ i)))
      (apply #'nelisp--make-record
             (cons (nelisp--record-type seq) (nreverse slots)))))
   ((vectorp seq)
    (let* ((n (length seq))
           (copy (make-vector n nil))
           (i 0))
      (while (< i n)
        (aset copy i (aref seq i))
        (setq i (1+ i)))
      copy))
   ;; The old arm here returned the object unchanged, so `(copy-sequence 5)'
   ;; answered 5 where Emacs signals -- and a caller that copied in order to
   ;; mutate went on to mutate the original.
   (t (signal 'wrong-type-argument (list 'sequencep seq)))))
(defun message (&rest args)
  (cond
   ((null args) nil)
   ;; (message nil ...) clears the echo area in host Emacs — mirror
   ;; that by returning nil without writing.
   ((null (car args)) nil)
   (t (let ((s (apply (function format) args)))
        (nelisp--write-stderr-line s)
        s))))

;; Rust-min batch 7a (2026-05-07, Doc 50 stage 1): hash-table API
;; surface migrated from Rust to elisp on top of the new low-level
;; iter primitive `nelisp--hash-pairs' (see
;; build-tool/src/eval/builtins.rs `bi_hash_pairs').  4 builtins
;; collapse into 1 Rust primitive + 4 short elisp wrappers.
;;
;;   `nelisp--hash-pairs h' → ((K1 . V1) (K2 . V2) ...) in insertion
;;   order, with FRESH cons cells (= callers may mutate spine; key/
;;   value Sexp are clone'd, cheap for Rc-shared variants).
;;
;; Pre-7a (= batch 6k) had `hash-table-keys' / `-values' fold
;; `maphash' through closure-setq write-through.  7a rewires both to
;; `mapcar' over `nelisp--hash-pairs' — same O(n), no FrameCell
;; round-trip, plus simpler call shape.  `maphash' / `hash-table-count'
;; gain elisp definitions for the first time.

(defun hash-table-count (table)
  (length (nelisp--hash-pairs table)))

(defun maphash (fn table)
  "Call FN with each KEY / VALUE pair in TABLE.  Return nil.
The pairs are visited in insertion order using a snapshot taken at
call time, so it is safe for FN to mutate TABLE during the walk
(= same semantic as the previous `bi_maphash' which cloned
`entries' upfront)."
  (let ((cur (nelisp--hash-pairs table)))
    (while cur
      (let ((p (car cur)))
        (funcall fn (car p) (cdr p)))
      (setq cur (cdr cur))))
  nil)

;; Doc 163 Phase C (2026-07-06): `intern-soft' previously routed a string
;; NAME straight through `intern', which never soft-fails -- every probe
;; interned a fresh symbol and returned it, so `(while (setq x (intern-soft
;; ...))) ...)'-shaped discovery loops (e.g. Gnus message.el's
;; `message-cited-text-N' face probe) never terminated.  A real elisp-level
;; "is this name already interned?" check requires observing the SAME
;; physical intern region the reader interns into while reading source (a
;; registry populated only by explicit runtime `intern' calls would
;; under-count and still false-negative), so the fix is a native
;; lookup-without-insert primitive: `nelisp--intern-lookup' probes
;; `nl_alloc_symbol''s open-addressing intern table (see
;; `nl_intern_lookup' in lisp/nelisp-cc-nlstr-direct-ops.el) and returns
;; nil on a miss WITHOUT inserting -- a fresh cons/name-buffer is never
;; allocated for a not-yet-interned name, so calling `intern-soft' has no
;; side effect (two consecutive `intern-soft' calls on the same
;; never-interned name both return nil; a name only starts returning its
;; symbol once something ELSE actually `intern's it).
(defvar nelisp--obarray-marker (make-symbol "nelisp-obarray-marker"))

(defun obarrayp (object)
  "Return non-nil when OBJECT has the private NeLisp obarray shape."
  (and (recordp object)
       (= (nelisp--record-length object) 3)
       (eq (nelisp--record-type object) 'obarray)
       (eq (nelisp--record-ref object 0) nelisp--obarray-marker)
       (hash-table-p (nelisp--record-ref object 1))
       (eq (hash-table-test (nelisp--record-ref object 1)) 'equal)))

(defun obarray-make (&rest args)
  "Return a fresh obarray with a private native hash table."
  (when (> (length args) 1)
    (signal 'wrong-number-of-arguments (list 'obarray-make (length args))))
  (when (and args (car args)
             (or (not (integerp (car args))) (< (car args) 0)))
    (signal 'wrong-type-argument (list 'wholenump (car args))))
  (nelisp--make-record 'obarray nelisp--obarray-marker
                       (make-hash-table :test 'equal)))


(defun nelisp--obarray-table (obarray)
  (unless (obarrayp obarray)
    (signal 'wrong-type-argument (list 'obarrayp obarray)))
  (nelisp--record-ref obarray 1))

(defun nelisp--obarray-name (name)
  (cond ((stringp name) name)
        ((symbolp name) (symbol-name name))
        (t (signal 'wrong-type-argument (list 'stringp name)))))

(defun nelisp--obarray-intern (name obarray)
  "Intern string NAME into private OBARRAY, returning its canonical symbol."
  (unless (stringp name)
    (signal 'wrong-type-argument (list 'stringp name)))
  (let* ((table (nelisp--obarray-table obarray))
         (symbol (gethash name table)))
    (or symbol
        (let ((fresh (make-symbol name)))
          (puthash name fresh table)
          fresh))))

(defun intern-soft (name &optional obarray)
  "Return the symbol named NAME if it is interned in OBARRAY, else nil."
  (if obarray
      (let* ((table (nelisp--obarray-table obarray))
             (found (gethash (nelisp--obarray-name name) table)))
        (if (and (symbolp name) (not (eq found name))) nil found))
    (cond ((symbolp name)
           (let ((found (nelisp--intern-lookup (symbol-name name))))
             (and (eq found name) found)))
          ((stringp name) (nelisp--intern-lookup name))
          (t (signal 'wrong-type-argument (list 'stringp name))))))

(defun unintern (name &optional obarray)
  "Remove NAME from OBARRAY and return non-nil when it was present.
The standalone global intern table has no removal operation yet; pass an
obarray returned by `obarray-make' for supported removal."
  (unless obarray
    (signal 'unsupported-feature '(global-unintern)))
  (let* ((table (nelisp--obarray-table obarray))
         (key (nelisp--obarray-name name))
         (found (gethash key table)))
    (if (and found (or (not (symbolp name)) (eq found name)))
        (progn (remhash key table) t)
      nil)))

(defun mapatoms (function &optional obarray)
  "Call FUNCTION for each symbol interned in OBARRAY.
The standalone global intern table has no iteration operation yet; pass an
obarray returned by `obarray-make' for supported iteration."
  (unless obarray
    (signal 'unsupported-feature '(global-mapatoms)))
  (maphash (lambda (_name symbol) (funcall function symbol))
           (nelisp--obarray-table obarray))
  nil)

;; Rust-min batch 6m (2026-05-06): `error' migrated from Rust to
;; elisp.  The previous `bi_error' was a 3-step pipeline:
;;   (1) build msg = `bi_format'(format-string, &args[1..]) when
;;       args[0] is a string, else prin1-to-string(args[0]),
;;       else "" for empty args
;;   (2) signal 'error with `(list MSG)' as the data list
;; All steps are pure elisp once `format' is in elisp (see
;; lisp/nelisp-stdlib-plist-str.el — Rust-min batch 6m above).
;; Migrating `error' too lets us delete `bi_format' + the format
;; helpers (FormatSpec / pad_field / fmt_int_with_sign /
;; fmt_float_default) wholesale from Rust.
(defun error (string &rest args)
  "Signal an error with a message made by `format-message'."
  (signal 'error (list (apply #'format-message string args))))

;; Rust-min batch 6i (2026-05-06): `princ' migrated from Rust to
;; elisp.  The previous `bi_princ' was just a stringp / Display
;; dispatch wrapped around a stdout writeln:
;;   stringp arg → write the string bytes verbatim
;;   else        → write `format!("{}", arg)' (= `prin1-to-string')
;; Only the byte-write needs Rust now (`nelisp--write-stdout-bytes').
;;
;; NOTE: must come before the batch-6e `(defalias 'print 'princ)' so
;; the eager symbol-resolution in `bi_defalias' sees the elisp def.
(defvar standard-output nil
  "Output stream for `princ'/`prin1'/`print'/`terpri' (Doc 22 A9).")

(defun nelisp--emit-to-stream (str stream)
  "Send STR to STREAM.
Function streams receive one character at a time; buffer streams are
best-effort when the relevant buffer functions are present; all other
streams fall back to stdout."
  (cond
   ((functionp stream)
    (let ((i 0)
          (n (length str)))
      (while (< i n)
        (funcall stream (aref str i))
        (setq i (1+ i)))))
   ((and (fboundp 'bufferp)
         (bufferp stream)
         (fboundp 'with-current-buffer)
         (fboundp 'insert))
    (with-current-buffer stream
      (insert str)))
   (t
    (nelisp--write-stdout-bytes str))))

(defun princ (object &optional stream)
  "Print OBJECT with no quoting to STREAM or `standard-output' (Doc 22 A9)."
  (let ((s (or stream standard-output)))
    (if (or (null s) (eq s t))
        (nelisp--write-stdout-bytes (nelisp--prn-to-string object nil))
      (nelisp--emit-to-stream
       (if (stringp object) object (nelisp--prn-to-string object nil))
       s)))
  object)

;; Rust-min batch 7b (2026-05-07, Doc 50 stage 2 first slice): file
;; existence / type predicates migrated from Rust to elisp on top of a
;; new POSIX syscall primitive `nelisp--syscall-stat' (see
;; build-tool/src/eval/builtins.rs `bi_syscall_stat').  4 builtins
;; collapse into 1 Rust primitive + 4 short elisp wrappers, mirroring
;; the batch 7a hash-table iter pattern (Doc 50 §4 stage 1+2).
;;
;;   `nelisp--syscall-stat PATH' → `'absent' / `'file' / `'directory'
;;
;; The primitive does the same `default-directory'-relative path
;; normalization that `bi_file_exists_p' & friends used; elisp side is
;; pure tag dispatch.  `file-readable-p' currently returns nil for
;; directories — same as the prior Rust impl (= `metadata().is_file()'
;; only).  Host emacs returns t for readable directories; that
;; refinement is left to a follow-up batch (would need a separate
;; `nelisp--syscall-access' primitive for the `R_OK' bit).

(defun file-exists-p (path)
  (let ((s (nelisp--syscall-stat path)))
    (or (eq s 'file) (eq s 'directory))))

(defun file-readable-p (path)
  (eq (nelisp--syscall-stat path) 'file))

(defun file-directory-p (path)
  (eq (nelisp--syscall-stat path) 'directory))

(defun file-regular-p (path)
  (eq (nelisp--syscall-stat path) 'file))

;; Rust-min batch 7d (2026-05-07, Doc 50 stage 2): `expand-file-name'
;; and `file-truename' migrated from Rust to elisp.  expand-file-name
;; is pure path arithmetic + a `default-directory' lookup; it needs
;; ZERO new primitives (= file-name-as-directory + concat + aref are
;; all elisp-side).  file-truename adds 1 syscall primitive
;; (`nelisp--syscall-canonicalize' = std::fs::canonicalize wrapper)
;; for the symlink-resolve sliver, with elisp fall-back-on-error
;; matching the prior Rust `unwrap_or(full)' behaviour.
;;
;; The Rust impl had a `current_dir()' fallback for the case where
;; both BASE arg and `default-directory' were nil; NeLisp always
;; sets `default-directory' at startup so that fallback never fired
;; in practice and is dropped here.

;; Kept in step with scripts/nelisp-stdlib-prelude.el, the copy the
;; standalone runs; `make ns-gate' reports any drift.
(defun nelisp--path-split (s)
  ;; Split S on / and drop empty components, so a// collapses like Emacs.
  ;; One substring per component rather than one concat per character -- see
  ;; the prelude copy's own comment (Doc 201 §6.8) for the measurement.
  (let ((out nil) (start 0) (i 0) (n (length s)))
    (while (< i n)
      (when (eq (aref s i) ?/)
        (when (> i start) (setq out (cons (substring s start i) out)))
        (setq start (1+ i)))
      (setq i (1+ i)))
    (when (> n start) (setq out (cons (substring s start n) out)))
    (nreverse out)))

;; This used to concatenate and stop -- no `.', no `..', no `~', no
;; collapsing of doubled slashes, and an empty NAME came back empty.  So
;; (expand-file-name "a/../b") answered /base/dir/a/../b and
;; (expand-file-name "~/x") answered ~/x, neither of which is a path
;; anything else can compare with `equal' against one Emacs produced.  For
;; a runtime meant to host an editor that is a daily defect: buffer names,
;; `locate-library' hits and every cache key built from a path are all
;; affected.  Measured 2026-08-19 against Emacs 30.1.

(defun expand-file-name (path &optional base)
  (let* ((p (if (null path) "" path))
         (p (if (and (> (length p) 0) (eq (aref p 0) ?~)
                     (if (= (length p) 1) 1 (eq (aref p 1) ?/)))
                (concat (or (getenv "HOME") "~") (substring p 1))
              p))
         (absolute (if (= (length p) 0) nil (eq (aref p 0) ?/)))
         (trailing (if (= (length p) 0) nil
                     (eq (aref p (- (length p) 1)) ?/)))
         (anchor
          (if absolute ""
            (let ((b (or base
                         (and (boundp 'default-directory) default-directory)
                         "/")))
              (if (if (> (length b) 0) (eq (aref b 0) ?/) nil)
                  (file-name-as-directory b)
                (file-name-as-directory (expand-file-name b))))))
         (full (if absolute p (concat anchor p)))
         (parts (nelisp--path-split full))
         (stack nil))
    (while parts
      (let ((c (car parts)))
        (cond
         ((equal c ".") nil)
         ((equal c "..") (setq stack (cdr stack)))
         (t (setq stack (cons c stack)))))
      (setq parts (cdr parts)))
    (setq stack (nreverse stack))
    (let ((res (concat "/" (mapconcat 'identity stack "/"))))
      (if (if trailing (> (length stack) 0) nil)
          (concat res "/")
        res))))

;; Emacs strips backup suffixes before asking about the extension, which
;; is why (file-name-extension "foo.txt~") is "txt" and not "txt~".  There
;; was no `file-name-sans-versions' here at all, so a backup name reported
;; an extension no file ever has -- enough to send a mode lookup or a
;; suffix comparison down the wrong path.  Two shapes are stripped, both
;; measured against Emacs 30.1: a trailing ~, and a trailing .~N~ where N
;; is digits.  Nothing else: "a~b.txt" and "foo.txt.~1~x" are left alone.

(defun file-truename (path &optional counter _prev-dirs)
    ;; Two predicates, by what the argument is: a SYMBOL (nil included) gets
    ;; `arrayp', anything else `stringp'.  Measured across nil / 1 / a
    ;; symbol / a vector / a float -- guessing one name gets three of the
    ;; five wrong.
    (unless (stringp path)
      (signal 'wrong-type-argument
              (list (if (symbolp path) 'arrayp 'stringp) path)))
    ;; COUNTER is a symlink-depth list in Emacs, and it names `listp'.
    (unless (listp counter) (signal 'wrong-type-argument (list 'listp counter)))
    (expand-file-name path))

;; Rust-min batch 7c (2026-05-07, Doc 50 stage 2): `directory-files'
;; migrated from Rust to elisp on top of the new readdir syscall
;; primitive `nelisp--syscall-readdir' (see
;; build-tool/src/eval/builtins.rs `bi_syscall_readdir').  The
;; primitive returns `(ABS-DIR NAME ...)' or nil for errors; this
;; wrapper drives the sort / regex match / FULL prefix / COUNT clip
;; that used to live in Rust.
;;
;; Caveat preserved from the prior Rust impl: when MATCH is supplied
;; the prior code did substring matching (not real regex) after
;; trimming `\\\\`' / `\\\\''  delimiters.  This rewrite uses
;; `string-match-p' (= a real regex primitive that's still Rust-side)
;; so callers passing real regexp patterns now work as expected;
;; tree-internal callers were all passing nil for MATCH so no
;; behavioural surprise.

(defun directory-files (dir &optional full match nosort count)
  "Return a list of names of files in directory DIR.
FULL non-nil → return absolute paths (= prepends DIR/).
MATCH non-nil → keep only names matching this regexp (via
  `string-match-p').
NOSORT non-nil → preserve readdir order (= filesystem order); the
  default sorts lexicographically by `string-lessp'.
COUNT non-nil → clip to at most COUNT entries (post-filter, post-sort)."
  (let ((rd (nelisp--syscall-readdir dir)))
    (if (null rd)
        nil
      (let ((abs-dir (car rd))
            (entries (cdr rd)))
        (when match
          (setq entries
                (let ((acc nil) (cur entries))
                  (while cur
                    (when (string-match-p match (car cur))
                      (setq acc (cons (car cur) acc)))
                    (setq cur (cdr cur)))
                  (nreverse acc))))
        (unless nosort
          (setq entries (sort entries (function string-lessp))))
        (when (and count (< count (length entries)))
          (setq entries
                (let ((acc nil) (cur entries) (i 0))
                  (while (and cur (< i count))
                    (setq acc (cons (car cur) acc))
                    (setq cur (cdr cur))
                    (setq i (1+ i)))
                  (nreverse acc))))
        (when full
          (setq entries
                (mapcar (function (lambda (n) (concat abs-dir "/" n)))
                        entries)))
        entries))))

;; Rust-min batch 7e (2026-05-07, Doc 50 stage 2): `locate-library'
;; migrated from Rust to elisp.  Walks `default-directory' +
;; `load-path' and probes each candidate with `nelisp--syscall-stat'.
;; Suffix logic = the as-given name plus a `.el'-appended variant
;; (skipped when name already ends in `.el').  Mirrors the prior Rust
;; `locate_load_target' shape but built on existing primitives —
;; `expand-file-name' (batch 7d) for the absolute-vs-relative join and
;; `nelisp--syscall-stat' (batch 7b) for the existence probe.
;;
;; The companion `bi_load' Rust-side still owns its own private copy
;; of the same probe (= `locate_load_target' helper); leaving it there
;; sidesteps a re-entrancy hazard while `load' itself is still Rust.
;; A future batch can fold both onto a single elisp helper once
;; `load' moves elisp-side as well.

(defun nelisp--locate-probe (cand suffixes)
  "Return CAND + first suffix from SUFFIXES whose path resolves to a
regular file (per `nelisp--syscall-stat'), or nil if none match."
  (let ((cur suffixes) (hit nil))
    (while (and cur (null hit))
      (let ((p (concat cand (car cur))))
        (when (eq (nelisp--syscall-stat p) 'file)
          (setq hit p)))
      (setq cur (cdr cur)))
    hit))

(defun nelisp--locate-source-file-regular (filename path suffixes)
  "Find FILENAME in PATH with SUFFIXES, accepting regular files only."
  (let ((dirs path) (hit nil))
    (while (and dirs (null hit))
      (let ((dir (car dirs)))
        (when (stringp dir)
          (setq hit
                (nelisp--locate-probe
                 (expand-file-name filename dir) suffixes))))
      (setq dirs (cdr dirs)))
    hit))

;; Rust-min batch 7f (2026-05-07, Doc 50 stage 2): `load' migrated
;; from Rust to elisp on top of two new I/O / reader primitives:
;;   - `nelisp--syscall-read-file'      = `std::fs::read_to_string'
;;   - `nelisp--read-all-from-string'   = `reader::read_all'
;; combined with the elisp `locate-library' (batch 7e) and
;; `file-name-directory' (Rust-min 2026-05-06).
;;
;; Behaviour matches the prior `bi_load' contract:
;;   1. Resolve FILE to a regular source file (.el, then bare path),
;;      independently of `locate-library''s .elc-first discovery order;
;;      if not found and NOERROR is nil, signal `file-error'.
;;   2. Slurp file via `nelisp--syscall-read-file'; if it returns nil
;;      and NOERROR is nil, signal `file-error' "read error".
;;   3. Read/eval top-level forms incrementally via `read-from-string'.
;;      This avoids retaining the entire source AST for large files.
;;   4. Dynamically rebind `load-file-name' / `default-directory' to
;;      the resolved file + its parent directory; eval each form in
;;      order.
;;   5. Restore the prior bindings unconditionally (= `unwind-
;;      protect') so an error mid-load doesn't leak the load context.
;;   6. Return t on success, nil if NOERROR caught a failure.
;;
;; The NOMESSAGE / NOSUFFIX / MUST-SUFFIX optional args are accepted
;; for host-Emacs source compatibility but ignored — the prior Rust
;; `bi_load' ignored them too (NeLisp doesn't byte-compile so there's
;; no `.elc' suffix fork to worry about).
;;
;; `bi_require' (Rust-side) now dispatches into this elisp `load'
;; through the function cell, so a user-level `(defalias 'load ...)'
;; redefinition is honoured for `require' as well.

(defvar load-garbage-collect-interval 64
  "Number of forms between opportunistic `garbage-collect' calls in `load'.
Nil or 0 disables the periodic collection.  The standalone reader uses a
flat arena, so large source files must not keep every already-read
top-level form reachable until the end of the load.")

(defun nelisp--load-skip-space-and-comments (source pos)
  "Return first non-whitespace/comment position in SOURCE at or after POS."
  (let ((len (length source))
        (done nil))
    (while (and (< pos len) (not done))
      (let ((c (aref source pos)))
        (cond
         ((or (= c ?\s) (= c ?\t) (= c ?\n) (= c ?\r) (= c ?\f))
          (setq pos (+ pos 1)))
         ((= c ?\;)
          (while (and (< pos len) (not (= (aref source pos) ?\n)))
            (setq pos (+ pos 1))))
         (t
          (setq done t)))))
    pos))

(defun nelisp--load-eager-expand-eval (form macroexpand)
  "Expand and evaluate one source FORM as GNU readevalloop does.
The genuine `internal-macroexpand-for-load' owns expansion errors."
  (if (not macroexpand)
      (eval form)
    (setq form (funcall macroexpand form nil))
    (if (eq (car-safe form) 'progn)
        (let ((result nil))
          (dolist (subform (cdr form))
            (setq result (nelisp--load-eager-expand-eval subform macroexpand)))
          result)
      (eval (funcall macroexpand form t)))))

(defun nelisp--load-eval-source-incremental (source)
  "Read and eval SOURCE top-level forms one at a time.
Return the value of the last form.  This deliberately avoids
`nelisp--read-all-from-string', which materializes the whole AST and can
overflow the standalone arena on upstream-sized package files."
  (let ((pos 0)
        (len (length source))
        (last nil)
        (count 0)
        (macroexpand (and (fboundp 'internal-macroexpand-for-load)
                          (not (and load-file-name
                                    (string-suffix-p ".elc" load-file-name)))
                          'internal-macroexpand-for-load))
        (macroexp--dynvars (and (boundp 'macroexp--dynvars) macroexp--dynvars)))
    (while (progn
             (setq pos (nelisp--load-skip-space-and-comments source pos))
             (< pos len))
      (let ((res (read-from-string source pos)))
        (when (or (not (consp res)) (<= (cdr res) pos))
          (signal 'end-of-file (list "load reader made no progress" pos)))
        (setq last (nelisp--load-eager-expand-eval (car res) macroexpand))
        (setq pos (cdr res))
        (setq count (+ count 1))
        (when (and load-garbage-collect-interval
                   (> load-garbage-collect-interval 0)
                   (= (% count load-garbage-collect-interval) 0)
                   (fboundp 'garbage-collect)
                   (or (not (fboundp 'nelisp--gc-pressure))
                       (>= (nelisp--gc-pressure) 100)))
          (garbage-collect))))
    last))

(defun load (file &optional noerror _nomessage _nosuffix _must-suffix)
  "Execute the elisp file FILE.  See `nelisp-stdlib-misc.el' top-of-
section comment for the full contract."
  ;; This runtime evaluates source text only.  `locate-library' exposes
  ;; GNU's .elc-first discovery order, but the source loader must continue
  ;; to resolve .el (or an explicitly named source path) without reading a
  ;; GNU bytecode artifact as text.
  (let ((resolved (nelisp--locate-source-file-regular file load-path '(".el" ""))))
    (cond
     ((null resolved)
      (if noerror nil
        (signal 'file-missing (list "Cannot open load file"
                                    "No such file or directory" file))))
     (t
      (let ((source (nelisp--syscall-read-file resolved)))
        (cond
         ((null source)
          (if noerror nil
            (signal 'file-error (list "read error" resolved))))
         (t
          (let* ((parent (or (file-name-directory resolved) "./"))
                 (prior-lfn (and (boundp 'load-file-name)
                                 load-file-name))
                 (prior-dd (and (boundp 'default-directory)
                                default-directory))
                 (err-obj nil))
            (setq load-file-name resolved)
            (setq default-directory parent)
            (condition-case e
                (nelisp--load-eval-source-incremental source)
              (error (setq err-obj e)))
            (setq load-file-name prior-lfn)
            (setq default-directory prior-dd)
            (cond
             ((null err-obj) t)
             (noerror nil)
             (t (signal (car err-obj) (cdr err-obj))))))))))))

;; Rust-min batch 7i (2026-05-07, Doc 50 stage 2): `provide' / `featurep'
;; migrated from Rust to elisp.  The internal `Env::features' HashSet
;; is retired — `features' is now the single canonical state, the same
;; dynamic var host Emacs (and prior NeLisp callers reading `features'
;; directly) already used for introspection.  `bi_require' (Rust-side)
;; still orchestrates load + post-load contract checks but reads
;; provided-feature state through the elisp `featurep' fcell.
;;
;; `features' is a list of symbols, newest at the front (matching host
;; Emacs's contract).  `provide' is idempotent (`(memq feature
;; features)' guards the cons), `featurep' is a 1-line `memq'.

(defvar features nil
  "List of feature symbols already provided by `provide'.")

(defun provide (feature)
  "Mark FEATURE (a symbol) as available.  Adds it to `features' if not
already there.  Returns FEATURE."
  (unless (memq feature features)
    (setq features (cons feature features)))
  feature)

(defun featurep (feature)
  "Return t if FEATURE (a symbol) has been provided, else nil."
  (if (memq feature features) t nil))

(defun require (feature &optional filename noerror)
  "If FEATURE is not already provided, `load' FILENAME (or the symbol-name
of FEATURE if FILENAME is nil) and verify the load did `provide' it.
Returns FEATURE on success, nil on failure when NOERROR is non-nil,
or signals otherwise.  Replaces the deleted Rust `bi_require'."
  ;; GNU Frequire records (require . FEATURE) in load-history even when
  ;; FEATURE is already provided.
  (if (and (boundp 'nelisp--lh-seg) (or load-file-name nelisp--lh-seg))
      (nelisp--lh-req feature))
  (if (featurep feature)
      feature
    ;; Do not manufacture a successful `provide' merely because this early
    ;; bootstrap environment has not bound `load-path' yet.  `load' preserves
    ;; its file-missing condition here, which is the useful dependency error.
    (progn
      (load (or filename (symbol-name feature)) noerror)
      (if (featurep feature)
          feature
        (if noerror
            nil
          (signal 'error (list (format "Required feature `%s' was not provided"
                                       feature))))))))

;; Doc segI (vendor-emacs-lisp), Phase 2: mirror of the same block in
;; scripts/nelisp-stdlib-prelude.el.  This is the load-time plumbing the
;; four vendored Emacs files (vendor/emacs-lisp/{emacs-lisp/subr-x.el,
;; emacs-lisp/rx.el,emacs-lisp/cl-seq.el,calendar/time-date.el}) need to
;; `load' at all, measured by trying to load each real file and adding
;; exactly the name its first failure named, one at a time, until it
;; loaded -- not a general byte-run.el/lread.c reimplementation.  Each is
;; guarded so a runtime that already has the real thing keeps it.
(unless (fboundp 'make-obsolete)
  (defun make-obsolete (obsolete-name current-name &optional when)
    "NeLisp standalone stub for Emacs's `make-obsolete'.
Records CURRENT-NAME/WHEN on OBSOLETE-NAME's `byte-obsolete-info'
property, matching real Emacs bookkeeping, but installs no compile-time
or runtime obsolescence warning -- this runtime does not warn."
    (put obsolete-name 'byte-obsolete-info (list current-name nil when))
    obsolete-name))

(unless (fboundp 'make-obsolete-variable)
  (defun make-obsolete-variable (obsolete-name current-name &optional when access-type)
    "NeLisp standalone stub for Emacs's `make-obsolete-variable'.
Records bookkeeping on OBSOLETE-NAME's `byte-obsolete-variable'
property; installs no warning."
    (put obsolete-name 'byte-obsolete-variable (list current-name when access-type))
    obsolete-name))

(unless (fboundp 'define-obsolete-function-alias)
  (defmacro define-obsolete-function-alias (obsolete-name current-name &optional when docstring)
    "NeLisp standalone stub for Emacs's `define-obsolete-function-alias'.
Defines OBSOLETE-NAME as a real `defalias' for CURRENT-NAME so callers
of the old name keep working, and records obsolescence via
`make-obsolete'; installs no compile-time warning."
    `(prog1 (defalias ,obsolete-name ,current-name ,docstring)
       (make-obsolete ,obsolete-name ,current-name ,when))))

(unless (fboundp 'define-obsolete-variable-alias)
  (defmacro define-obsolete-variable-alias (obsolete-name current-name &optional when docstring)
    "NeLisp standalone stub for Emacs's `define-obsolete-variable-alias'.
Defines OBSOLETE-NAME as a real `defvaralias' for CURRENT-NAME and
records obsolescence via `make-obsolete-variable'; installs no warning."
    `(prog1 (defvaralias ,obsolete-name ,current-name ,docstring)
       (make-obsolete-variable ,obsolete-name ,current-name ,when))))

(unless (fboundp 'autoload)
  (defun autoload (function file &optional docstring interactive type)
    "NeLisp standalone stub for Emacs's `autoload'.
Real Emacs defers FUNCTION's definition until first call, then loads
FILE.  This runtime does not implement on-demand loading: if FUNCTION
is not already bound, this binds it to a closure that signals a clear
error naming FILE if it is ever actually called, so a forward
reference some other, unloaded file was going to satisfy fails loudly
instead of silently doing nothing.  Vendored top-level `autoload'
calls are almost always forward references to sibling files this
segment does not load, so this is safe as a load-time no-op."
    (ignore docstring interactive type)
    (unless (fboundp function)
      (fset function
            (lambda (&rest _args)
              (error "`%s' is autoloaded from %S, which the standalone runtime does not load on demand"
                     function file))))
    function))

(unless (fboundp 'pcase-defmacro)
  (defmacro pcase-defmacro (name args &rest body)
    "NeLisp standalone stub for Emacs's `pcase-defmacro'.
This is Emacs's own implementation verbatim: it registers NAME as a
new pcase pattern by putting a macroexpander function on its
`pcase-macroexpander' property, which this runtime's own `pcase'
dispatch already reads -- not an approximation."
    (declare (indent 2) (doc-string 3))
    `(eval-and-compile
       (put ',name 'pcase-macroexpander (lambda ,args ,@body)))))

(unless (fboundp 'cl-ldiff)
  (defun cl-ldiff (list sublist)
    "NeLisp standalone stub for cl-lib's `cl-ldiff'.
This is Emacs's own implementation: a copy of LIST with the tail
SUBLIST (compared by `eq') removed, not an approximation."
    (let ((res nil))
      (while (and (consp list) (not (eq list sublist)))
        (push (pop list) res))
      (nreverse res))))

;; Doc segI (vendor-emacs-lisp) follow-up: `decoded-time-SLOT' accessors
;; for the `decoded-time' value vendored `calendar/time-date.el' reads
;; AND writes through, e.g. `decoded-time-add' (time-date.el line ~473):
;; `(cl-incf (decoded-time-year time) (decoded-time-year delta))'.  GNU
;; Emacs defines these nine accessors in `simple.el' (Emacs 31.1, around
;; line 11449), not in `time-date.el' -- only the file that USES them is
;; vendored here.  The struct is:
;;
;;   (cl-defstruct (decoded-time (:constructor nil) (:copier nil) (:type list))
;;     second minute hour day month year weekday (dst -1) zone)
;;
;; `:type list' makes every `decoded-time' value a plain 9-element list,
;; not a NeLisp record, so this tree's own `cl-defstruct' macro (above --
;; its docstring already says "no `:type', no `setf' integration") cannot
;; generate this: its accessors always call `nelisp--record-ref', which
;; needs an actual record and signals `(wrong-type-argument arrayp ...)'
;; on a plain list -- tried against this exact shape
;; (`(cl-defstruct (... (:type list)) ...)' then calling an accessor on a
;; literal 9-element list) and confirmed before writing the accessors
;; below by hand instead.  `(:constructor nil)' with no other
;; `:constructor' cell also means real Emacs never defines
;; `make-decoded-time' at all; nothing here defines it either.
;;
;; Guarded so host Emacs re-loading this file (`simple.el' always
;; preloaded there) keeps its real accessors.  Slot order/indices are
;; Emacs's own, verified against `(decode-time 0 t)' on host Emacs 31.1.
(unless (fboundp 'decoded-time-second)
  (defun decoded-time-second (time)
    "Return the seconds slot (index 0) of decoded time value TIME."
    (nth 0 time)))
(unless (fboundp 'decoded-time-minute)
  (defun decoded-time-minute (time)
    "Return the minutes slot (index 1) of decoded time value TIME."
    (nth 1 time)))
(unless (fboundp 'decoded-time-hour)
  (defun decoded-time-hour (time)
    "Return the hours slot (index 2) of decoded time value TIME."
    (nth 2 time)))
(unless (fboundp 'decoded-time-day)
  (defun decoded-time-day (time)
    "Return the day-of-month slot (index 3) of decoded time value TIME."
    (nth 3 time)))
(unless (fboundp 'decoded-time-month)
  (defun decoded-time-month (time)
    "Return the month slot (index 4) of decoded time value TIME."
    (nth 4 time)))
(unless (fboundp 'decoded-time-year)
  (defun decoded-time-year (time)
    "Return the year slot (index 5) of decoded time value TIME."
    (nth 5 time)))
(unless (fboundp 'decoded-time-weekday)
  (defun decoded-time-weekday (time)
    "Return the day-of-week slot (index 6) of decoded time value TIME."
    (nth 6 time)))
(unless (fboundp 'decoded-time-dst)
  (defun decoded-time-dst (time)
    "Return the daylight-saving-time slot (index 7) of decoded time value TIME."
    (nth 7 time)))
(unless (fboundp 'decoded-time-zone)
  (defun decoded-time-zone (time)
    "Return the UTC-offset/zone slot (index 8) of decoded time value TIME."
    (nth 8 time)))

;; Index table for the `setf' place clause added to `nelisp--setf-1'
;; below (search for this variable's name there).  A plain `defvar', not
;; a `cl-simple-setter' property: Doc 156/157 record that a top-level
;; `put' placed in this AOT-baked prelude does not persist into the
;; standalone boot image -- only definitions do (that is why `cl--find-
;; class''s own `cl-simple-setter' registration had to move into a
;; *loaded* file instead of living here).  A `defvar' with a literal
;; value is a definition and does persist -- the same premise
;; `nelisp-cl-macros--accessor-info' (cl-defstruct's own accessor/setf
;; table -- only forward-declared in this file, below, but truly defined
;; in `nelisp-cl-macros.el' / the prelude) already relies on -- so this
;; table is the setf-safe route for a hand-written, non-cl-defstruct
;; accessor set.
(defvar nelisp--decoded-time-accessor-index
  '((decoded-time-second . 0) (decoded-time-minute . 1)
    (decoded-time-hour . 2) (decoded-time-day . 3)
    (decoded-time-month . 4) (decoded-time-year . 5)
    (decoded-time-weekday . 6) (decoded-time-dst . 7)
    (decoded-time-zone . 8))
  "Accessor-symbol -> 0-based list index for the `decoded-time' slots.
Read by the `nelisp--setf-1' clause that gives these accessors a working
`setf' place; see the accessors themselves, defined just above.")

;; Rust-min batch 6e (2026-05-06): alias-only dispatch arms reduced
;; to `defalias'.  Each pair below previously routed through a
;; single Rust impl via `"foo" | "bar" => bi_<...>(args)' — the
;; aliasing was implementation-private and invisible to the
;; consumer.  Promoting it to a proper `defalias' shrinks the
;; dispatch + registered-name list and exposes the alias structure
;; (= `(symbol-function 'string=)' now returns `string-equal' so
;; callers can distinguish the canonical name).
;; Was a bare `(defalias 'equal-including-properties 'equal)', which
;; ignored string text properties entirely.  That was defensible only
;; while this file had no property storage; it has had one since
;; `nelisp--tp-string-properties' / `put-text-property' / `get-text-property'
;; (below) were added, so the alias silently went stale.  Matches the
;; standalone prelude's `equal-including-properties' (scripts/nelisp-stdlib-prelude.el),
;; using this file's own `gethash'-on-`nelisp--tp-string-properties'
;; accessor in place of the prelude's unified `nelisp--tp-get-intervals'.
(defun equal-including-properties (a b)
  "Like `equal', but for strings also compares text properties."
  (and (equal a b)
       (if (and (stringp a) (stringp b))
           (let ((la (gethash a nelisp--tp-string-properties))
                 (lb (gethash b nelisp--tp-string-properties)))
             (or (and (null la) (null lb))
                 (let ((n (length a)) (i 0) (ok t))
                   (while (and ok (< i n))
                     (unless (equal (nelisp--tp-plist-at i la)
                                    (nelisp--tp-plist-at i lb))
                       (setq ok nil))
                     (setq i (1+ i)))
                   ok)))
         t)))
;; `eql' is NOT `equal': strings and conses compare by identity, numbers by
;; same-type value (Doc 201 §6.17).  Guarded so a runtime that already has
;; the right `eql' -- the standalone prelude, host Emacs -- keeps it; the
;; unconditional `(defalias 'eql 'equal)' this replaces made every `eql'
;; and `memql' on strings answer by contents wherever this file was loaded.
(unless (fboundp 'eql)
  (defun eql (a b)
    (cond
     ((eq a b) t)
     ((and (floatp a) (floatp b)) (equal a b))
     ((and (integerp a) (integerp b)) (= a b))
     (t nil))))
(unless (fboundp 'lsh)
  (defun lsh (value count)
    ;; Measured: only a NON-NUMBER in argument one names
    ;; `number-or-marker-p'.  Everything else -- a float anywhere, or a
    ;; non-number in argument two -- names `integerp'.
    ;;   (lsh "a" 1) -> number-or-marker-p    (lsh 48 "a") -> integerp
    ;;   (lsh 1.5 1) -> integerp              (lsh 1 1.5)  -> integerp
    (unless (numberp value) (signal 'wrong-type-argument (list 'number-or-marker-p value)))
    (unless (integerp value) (signal 'wrong-type-argument (list 'integerp value)))
    (unless (integerp count) (signal 'wrong-type-argument (list 'integerp count)))
    (if (>= count 0)
        (ash value count)
      (if (>= value 0)
          (ash value count)
        ;; A right shift of a negative value fills with zeros, so the answer
        ;; is the UNSIGNED 62-bit pattern shifted.  One masked step does the
        ;; conversion: shift right once arithmetically, then clear the sign
        ;; bits the shift copied in.  The remaining places are an ordinary
        ;; `ash' on a value that is now positive.
        ;;
        ;; The mask is `most-positive-fixnum' (2^61-1) -- this is Emacs 30's
        ;; own subr.el `lsh' formulation.  It used to be written as
        ;; `(1- (ash 1 61))' on the theory that `(ash 1 61)' wraps negative
        ;; in this runtime; commit 00be3b502 made `ash' promote to a Bignum
        ;; instead of wrapping, so that form now signals
        ;; `(wrong-type-argument number-or-marker-p 2305843009213693952)'
        ;; because `1-' does not accept a Bignum yet.  `most-positive-fixnum'
        ;; names the same bit pattern without going through `ash' at all.
        (ash (logand (ash value -1) most-positive-fixnum) (+ count 1))))))
(defalias 'sxhash-equal 'sxhash)
;; Identity hashes: keep a runtime's own (the standalone's `sxhash-eq' is a
;; native arm, Doc 201 §6.17) and only fill the gap on one that has none.
(unless (fboundp 'sxhash-eq) (defalias 'sxhash-eq 'sxhash))
(unless (fboundp 'sxhash-eql) (defalias 'sxhash-eql 'sxhash))
(defalias 'string= 'string-equal)
(defalias 'print 'princ)

;; Wave 10.1d self-host follow-up (2026-05-23): coding-system stubs.
;; NeLisp standalone has no encode-coding-system infrastructure but
;; AOT / elf-write / pe-write / mach-o-write helpers use
;; (encode-coding-string s 'utf-8 t) to convert to UTF-8 bytes.
;; NeLisp strings are internally UTF-8 multibyte (verified via
;; (string-bytes "あ") = 3), so for 'utf-8 the encode is identity.
;; Other codings unsupported (= error if requested).
(unless (fboundp 'encode-coding-string)
  (unless (fboundp 'nelisp--check-symbol)
    (defun nelisp--check-symbol (x)
      (unless (symbolp x) (signal 'wrong-type-argument (list 'symbolp x)))
      x))

  (defun encode-coding-string (str coding &optional _nocopy)
    (nelisp--check-string str)
    (nelisp--check-symbol coding)
    ;; `utf-8' and `latin-1' both answer the string unchanged (every string
    ;; is already UTF-8 bytes here); an UNKNOWN coding system is a
    ;; `coding-system-error', the condition Emacs signals.
    ;; Doc 205 P2: `utf-8-unix' only -- it is the one true alias of `utf-8'
    ;; (`coding-system-base' on host Emacs 30.1).  All four copies of this
    ;; list move together; see the note this file already carries below.
    (when (and coding (not (memq coding '(utf-8 utf-8-unix latin-1 binary
						no-conversion us-ascii undecided
						prefer-utf-8))))
      (signal 'coding-system-error (list coding)))
    (when nil
      (signal 'error
              (list (format "encode-coding-string stub: only utf-8 supported, got %S"
                            coding))))
    ;; Not the identity: the CONVERSION is a no-op (a string's payload is
    ;; already UTF-8) but the RESULT KIND is the whole observable
    ;; difference -- `length' must count bytes here.  Same change as the
    ;; prelude's own copy of this function; they are read by different
    ;; consumers and both were wrong (v1.2.1 parity gap 6).
    (if (fboundp 'string-as-unibyte) (string-as-unibyte str) str)))

(unless (fboundp 'decode-coding-string)
  (defun decode-coding-string (str coding &optional _nocopy)
    (nelisp--check-string str)
    (nelisp--check-symbol coding)
    ;; `utf-8' and `latin-1' both answer the string unchanged (every string
    ;; is already UTF-8 bytes here); an UNKNOWN coding system is a
    ;; `coding-system-error', the condition Emacs signals.
    ;; Doc 205 P2: `utf-8-unix' only, same reasoning as the
    ;; `encode-coding-string' copy above.
    (when (and coding (not (memq coding '(utf-8 utf-8-unix latin-1 binary
                                          no-conversion us-ascii undecided
                                          prefer-utf-8))))
      (signal 'coding-system-error (list coding)))
    (when nil
      (signal 'error
              (list (format "decode-coding-string stub: only utf-8 supported, got %S"
                            coding))))
    ;; The mirror of `encode-coding-string' above: no byte conversion, but
    ;; the result is multibyte, so `length' counts characters.
    (if (fboundp 'string-as-multibyte) (string-as-multibyte str) str)))

;; feat/standalone-agent-segC-prelude item 3: same as the prelude's
;; copy -- see that file for the full rationale, including the two
;; documented (and pre-existing, for `no-conversion'/`raw-text')
;; divergences from real Emacs.  `buffer-substring'/`delete-region'/
;; `insert'/`goto-char'/`with-current-buffer'/`point'/`bufferp' are all
;; real Emacs subrs (a host running this file for real already has
;; them; a standalone image that already loaded the prelude does too),
;; so none of them need a `declare-function' the way this file's
;; earlier `nelisp-point-max'/`nelisp-point-min' forward declarations
;; did for prelude-only internal names.  `nelisp--coding-region-alias'/
;; `nelisp--coding-region-emit' below ARE defined inside `unless'
;; guards, which the byte-compiler cannot see through (same reason
;; e32dc661e declared the two stdin helpers); declared here so
;; `decode-coding-region'/`encode-coding-region' below do not add
;; "not known to be defined" diagnostics to this file's ceiling.
(declare-function nelisp--coding-region-alias "nelisp-stdlib-misc")
(declare-function nelisp--coding-region-emit "nelisp-stdlib-misc")
(unless (fboundp 'nelisp--coding-region-alias)
  (defun nelisp--coding-region-alias (coding-system)
    "Same as the prelude's copy."
    (if (eq coding-system 'raw-text) 'utf-8 coding-system)))

(unless (fboundp 'nelisp--coding-region-emit)
  (defun nelisp--coding-region-emit (converted start end destination)
    "Same as the prelude's copy."
    (cond
     ((eq destination t) converted)
     ((bufferp destination)
      (with-current-buffer destination
        (let ((pos (point)))
          (insert converted)
          (goto-char pos)))
      (length converted))
     (t
      (delete-region start end)
      (goto-char start)
      (insert converted)
      (length converted)))))

(defconst nelisp--coding-region-systems
  '(utf-8 utf-8-unix latin-1 binary no-conversion us-ascii undecided
    prefer-utf-8 raw-text)
  "Same as the prelude's copy.")

;; Doc D1 item 3: `nelisp--buffer-multibyte-p' is defined inside an
;; `unless' guard later in THIS SAME file (near `insert', below; Doc D1
;; item 2 already declares it there for that block's own callers), same
;; forward-reference shape as `nelisp--coding-region-alias'/`nelisp--
;; coding-region-emit' just above.  `nelisp--current-buffer' is the
;; same prelude-only dynamic variable this file's `insert'-adjacent
;; block (below) declares again later -- declared here too, earlier, so
;; THIS use does not byte-compile as a reference to a free variable.
(defvar nelisp--current-buffer)
(unless (fboundp 'decode-coding-region)
  (defun decode-coding-region (start end coding-system &optional destination)
    "Same as the prelude's copy: when DESTINATION is nil and the current
buffer is declared unibyte, this is a no-op on the buffer's bytes
(matching Emacs 31.1) and only the return value reports the would-be
decoded length.

(fn START END CODING-SYSTEM &optional DESTINATION)"
    (nelisp--check-symbol coding-system)
    (unless (or (memq coding-system nelisp--coding-region-systems)
                (and (fboundp 'coding-system-p) (coding-system-p coding-system)))
      (signal 'coding-system-error (list coding-system)))
    (let* ((raw (buffer-substring start end))
           (bytes (if (fboundp 'string-as-unibyte) (string-as-unibyte raw) raw))
           (decoded (decode-coding-string
                     bytes (nelisp--coding-region-alias coding-system))))
      (if (and (null destination)
               (not (nelisp--buffer-multibyte-p nelisp--current-buffer)))
          (length decoded)
        (nelisp--coding-region-emit decoded start end destination)))))

(unless (fboundp 'encode-coding-region)
  (defun encode-coding-region (start end coding-system &optional destination)
    "Same as the prelude's copy.

(fn START END CODING-SYSTEM &optional DESTINATION)"
    (nelisp--check-symbol coding-system)
    (unless (or (memq coding-system nelisp--coding-region-systems)
                (and (fboundp 'coding-system-p) (coding-system-p coding-system)))
      (signal 'coding-system-error (list coding-system)))
    (let* ((text (buffer-substring start end))
           (encoded (encode-coding-string
                     text (nelisp--coding-region-alias coding-system))))
      (nelisp--coding-region-emit encoded start end destination))))

;; Doc 188 P1 (2026-08-23) removed this file's `bufferp' stub.  It was
;; permanently, unconditionally `nil' ("no Sexp is a buffer") and dead in
;; its only real load context: this file is never `require'd (a repo-
;; wide grep finds none), only parsed -- never evaluated -- by host
;; Emacs tooling (`tools/nelisp-prelude-toplevel-check.el', `tools/
;; nelisp-generated-source-parse.el', both read-only) and by test/nelisp-
;; hooks-map-fixnum-test.el, which extracts only its hook/map.el forms
;; (see that file's own Commentary), never `bufferp'.  The real `bufferp'
;; -- and the buffer object this comment said did not exist -- now live
;; in scripts/nelisp-stdlib-prelude.el's Doc 188 P1 section, ported from
;; src/nelisp-buffer.el.

;; multibyte/unibyte distinction collapsed in NeLisp standalone
;; (= all strings are internally UTF-8 multibyte). Stubs return t
;; for stringp inputs so existing callers see a "multibyte string"
;; and don't take a unibyte conversion branch.
(unless (fboundp 'multibyte-string-p)
  (defun multibyte-string-p (obj) "NeLisp stub: t for stringp." (stringp obj)))
(unless (fboundp 'unibyte-string-p)
  (defun unibyte-string-p (_obj) "NeLisp stub: nil (= all strings multibyte)." nil))
;; Byte-identical to the prelude copy so `make ns-gate' polices the two.
(unless (fboundp 'nelisp--check-string)
  (defun nelisp--check-string (x)
    (unless (stringp x) (signal 'wrong-type-argument (list 'stringp x)))
    x))
(unless (fboundp 'string-as-multibyte)
  (defun string-as-multibyte (s)
    "NeLisp stub: identity, but STRINGP is still checked."
    (nelisp--check-string s)))
(unless (fboundp 'string-as-unibyte)
  (defun string-as-unibyte (s)
    "NeLisp stub: identity (= already UTF-8 bytes); STRINGP is still checked."
    (nelisp--check-string s)))
(unless (fboundp 'string-make-multibyte)
  (defun string-make-multibyte (s)
    "NeLisp stub: identity, but STRINGP is still checked."
    (nelisp--check-string s)))
(unless (fboundp 'string-make-unibyte)
  (defun string-make-unibyte (s)
    "NeLisp stub: identity, but STRINGP is still checked."
    (nelisp--check-string s)))

;; Buffer ops: the rest of this block used to be no-op/nil "NeLisp
;; standalone has no buffer Sexp" stubs for `buffer-string'/`current-
;; buffer'/`with-temp-buffer'/`insert'/`insert-file-contents'/`point-
;; min'/`point-max'/`goto-char'.  Doc 188 P1 (2026-08-23) removed them:
;; dead in this file's only real load context for the same reason as
;; `bufferp' above, and the premise ("no buffer Sexp") that justified
;; them is no longer true -- the real definitions now live in
;; scripts/nelisp-stdlib-prelude.el's Doc 188 P1 section.
;; `set-buffer-multibyte' USED to be listed here too, as a permanent
;; encoding-flag no-op -- Doc D1 item 2/3 gave it a real body (see
;; below, near `insert', where `nelisp--buffer-multibyte-table' and
;; `nelisp--current-buffer' are already in scope).

;; Wave 13 self-host follow-up (2026-05-23): write-region stub.
;; NeLisp standalone has no buffer object, so the
;; (write-region START END FILENAME ...) buffer-substring path
;; (= START / END as integer positions) is unsupported.  Three
;; live callers — nelisp-elf-write, nelisp-pe-write, nelisp-mach-o-
;; write — all pass a unibyte string as START and nil as END, then
;; APPEND=nil and VISIT='silent.  We support that subset.
;;
;; Behavior:
;;   START   = string of bytes to write (other type -> wrong-type)
;;   END     = nil (= write all of START)
;;             integer N (= write first N bytes; substring slice)
;;             other types currently unsupported
;;   APPEND  = nil  -> truncate-write (= nl-write-file's
;;             open(O_WRONLY|O_CREAT|O_TRUNC) semantic)
;;             non-nil -> signaled as unsupported (no APPEND caller
;;             in NeLisp standalone today)
;;   VISIT / LOCKNAME / MUSTBENEW = ignored
;;
;; Delegates the actual three-syscall chain (open + write + close)
;; to `nl-write-file', which is the AOT elisp object swap of
;; the same syscall body (Doc 117 §117.D.gaps.3 /
;; lisp/nelisp-cc-bi-nl-write-file.el).  `nl-write-file' uses
;; str-bytes-ptr / str-len so it is binary-safe; raw byte
;; sequences (= concat of unibyte-string chunks built by
;; nelisp-elf-write etc.) reach the kernel as-is.
;;
;; Returns nil to match the Emacs contract (= write-region returns
;; nil unless VISIT is a string, which our subset does not handle).
(unless (fboundp 'write-region)
  (defun write-region (start end filename &optional append _visit _lockname _mustbenew)
    "NeLisp stub: write the bytes of STRING START to FILENAME.

Subset signature for build-time .o / executable emission used by
`nelisp-elf-write-binary' and siblings.  See module commentary
for the full contract."
    (unless (stringp start)
      (signal 'wrong-type-argument (list 'stringp start)))
    (unless (stringp filename)
      (signal 'wrong-type-argument (list 'stringp filename)))
    (when append
      (signal 'error
              (list "write-region stub: APPEND not supported")))
    (let ((bytes (cond
                  ((null end) start)
                  ((integerp end) (substring start 0 end))
                  (t (signal 'wrong-type-argument
                             (list '(or null integerp) end))))))
      ;; `nl-write-file' returns `t' on success (Rust shim's
      ;; `kernel_path_ok' wraps the i64 rc as `Sexp::T').  On
      ;; kernel error it signals via `EvalError::internal' from
      ;; Rust, which surfaces here as an `error' before this
      ;; line runs — so a non-t return is unexpected.
      (let ((rc (nl-write-file filename bytes)))
        (unless (eq rc t)
          (signal 'error
                  (list (format "write-region stub: nl-write-file returned %S (expected t) path=%s"
                                rc filename))))))
    nil))

;; Wave 13 follow-up: set-file-modes stub.  `nelisp-elf-write-binary'
;; chmod's its output to #o755 after write-region.  NeLisp standalone
;; has no chmod primitive yet; nl-write-file already opens with mode
;; 0644 which is fine for .o files (= input to ld, not directly
;; exec'd).  Final-link executables that need +x will need a real
;; chmod primitive in a later wave; for now this stub silently no-
;; ops so the elf-write success path returns cleanly.
(unless (fboundp 'set-file-modes)
  (defun set-file-modes (filename mode &optional _flag)
    "Apply MODE to FILENAME via chmod(2) when a syscall primitive exists.
No-ops on substrates without `nelisp--syscall-path-int' (the historic stub)."
    (unless (integerp mode) (signal 'wrong-type-argument (list 'fixnump mode)))
    (nelisp--check-string filename)
    (when (fboundp 'nelisp--syscall-path-int)
      (let ((rc (nelisp--syscall-path-int 90 filename mode)))   ; chmod
        (unless (= rc 0)
          (error "set-file-modes: rc=%S %s" rc filename))))
    nil))

;; nelisp-stdlib-misc.el ends here
(unless (fboundp 'buffer-substring-no-properties)
  (defun buffer-substring-no-properties (start end)
    (unless (integerp start)
      (signal 'wrong-type-argument (list 'integer-or-marker-p start)))
    (unless (integerp end)
      (signal 'wrong-type-argument (list 'integer-or-marker-p end)))
    (buffer-substring start end)))

(unless (fboundp 'substring-no-properties)
  (defun substring-no-properties (string &optional from to)
    (substring string from to)))

;; ---------------------------------------------------------------------
;; Hooks: add-hook / remove-hook / run-hooks / run-hook-with-args /
;; run-hook-with-args-until-success / run-hook-with-args-until-failure.
;;
;; `add-hook' and `remove-hook' are GNU subr.el 31.1: with LOCAL the hook
;; becomes buffer-local and its local value holds a `t' element that means
;; "run the default value here"; DEPTH ordering lives in the hook's
;; `hook--depth-alist' property, an (uninterned) variable that is made local
;; together with the hook.  `run-hooks' and friends are eval.c
;; run_hook_with_args: a `t' element in the value runs the hook's DEFAULT
;; value (ignoring any `t' inside it), so with a purely global hook the
;; whole list runs again, exactly as before buffer-locals existed.
(defun nelisp--hook-alist-set (cell key value)
  "Return alist CELL with KEY mapped to VALUE (GNU `setf' of `alist-get')."
  (let ((pair (assq key cell)))
    (if pair (progn (setcdr pair value) cell)
      (cons (cons key value) cell))))

(unless (fboundp 'nelisp--hook-list-p)
  (defun nelisp--hook-list-p (val)
    "Return non-nil if VAL is a \"list of hook functions\" shape.
A hook value is instead a SINGLE function to call directly when it
satisfies `functionp' (this is what keeps a raw lambda form or closure
-- itself a cons -- from being walked as a list of functions) or is not
a cons at all (typically a symbol naming a function)."
    (and (consp val) (not (functionp val)))))

(unless (fboundp 'add-hook)
  (defun add-hook (hook function &optional depth local)
    "Add to the value of HOOK the function FUNCTION.
FUNCTION is not added if already present.  With non-nil LOCAL, make HOOK
buffer-local and add FUNCTION to the local value.  See Emacs's `add-hook'
for DEPTH.

(fn HOOK FUNCTION &optional DEPTH LOCAL)"
    (or (boundp hook) (set hook nil))
    (or (default-boundp hook) (set-default hook nil))
    (unless (numberp depth) (setq depth (if depth 90 0)))
    (if local
        (unless (local-variable-if-set-p hook)
          (set (make-local-variable hook) (list t)))
      ;; Detect the case where make-local-variable was used on a hook
      ;; and do what we used to do.
      (when (and (local-variable-if-set-p hook)
                 (not (and (consp (symbol-value hook))
                           (memq t (symbol-value hook)))))
        (setq local t)))
    (let ((hook-value (if local (symbol-value hook) (default-value hook))))
      ;; If the hook value is a single function, turn it into a list.
      (when (or (not (listp hook-value)) (functionp hook-value))
        (setq hook-value (list hook-value)))
      (unless (member function hook-value)
        (let ((depth-sym (get hook 'hook--depth-alist)))
          (unless (zerop depth)
            (unless depth-sym
              (setq depth-sym (make-symbol "depth-alist"))
              (set depth-sym nil)
              (put hook 'hook--depth-alist depth-sym))
            (if local (make-local-variable depth-sym))
            (let ((alist (if local (symbol-value depth-sym) (default-value depth-sym))))
              (setq alist (nelisp--hook-alist-set alist function depth))
              (if local (set depth-sym alist) (set-default depth-sym alist))))
          (setq hook-value
                (if (< 0 depth)
                    (append hook-value (list function))
                  (cons function hook-value)))
          (when depth-sym
            (let ((depth-alist (if local (symbol-value depth-sym)
                                 (default-value depth-sym))))
              (when depth-alist
                (setq hook-value
                      (sort (if (< 0 depth) hook-value (copy-sequence hook-value))
                            (lambda (f1 f2)
                              (< (let ((c (assq f1 depth-alist))) (if c (cdr c) 0))
                                 (let ((c (assq f2 depth-alist))) (if c (cdr c) 0)))))))))))
      (if local
          (progn
            ;; If HOOK isn't a permanent local, but FUNCTION wants to survive
            ;; a change of modes, mark HOOK as partially permanent.
            (and (symbolp function)
                 (get function 'permanent-local-hook)
                 (not (get hook 'permanent-local))
                 (put hook 'permanent-local 'permanent-local-hook))
            (set hook hook-value))
        (set-default hook hook-value)))))

(unless (fboundp 'remove-hook)
  (defun remove-hook (hook function &optional local)
    "Remove from the value of HOOK the function FUNCTION.
With non-nil LOCAL, operate on the buffer-local value.

(fn HOOK FUNCTION &optional LOCAL)"
    (or (boundp hook) (set hook nil))
    (or (default-boundp hook) (set-default hook nil))
    ;; Do nothing if LOCAL is t but this hook has no local binding.
    (unless (and local (not (local-variable-p hook)))
      ;; Detect the case where make-local-variable was used on a hook
      ;; and do what we used to do.
      (when (and (local-variable-p hook)
                 (not (and (consp (symbol-value hook))
                           (memq t (symbol-value hook)))))
        (setq local t))
      (let ((hook-value (if local (symbol-value hook) (default-value hook)))
            (old-fun nil))
        ;; Remove the function, for both the list and the non-list cases.
        (if (or (not (listp hook-value)) (eq (car hook-value) 'lambda))
            (when (equal hook-value function)
              (setq old-fun hook-value)
              (setq hook-value nil))
          (when (setq old-fun (car (member function hook-value)))
            (setq hook-value (remq old-fun hook-value))))
        (when old-fun
          ;; Remove auxiliary depth info to avoid leaks.
          (let* ((depth-sym (get hook 'hook--depth-alist))
                 (depth-alist (if depth-sym (if local (symbol-value depth-sym)
                                              (default-value depth-sym))))
                 (di (assq old-fun depth-alist)))
            (when di
              (if local
                  (set depth-sym (remq di depth-alist))
                (set-default depth-sym (remq di depth-alist))))))
        ;; Set the actual variable
        (if (not local)
            (set-default hook hook-value)
          (if (equal hook-value '(t))
              (kill-local-variable hook)
            (set hook hook-value)))))))

(unless (fboundp 'nelisp--run-hook-call)
  (defun nelisp--run-hook-call (fn args mode)
    "Call FN with ARGS; for MODE `until-success'/`until-failure', `throw'
to the `nelisp--run-hook' tag with the short-circuit result once FN's
return value decides the outcome.  Always returns nil (the caller reads
outcomes only through the throw or the final return of the walk)."
    (let ((r (apply fn args)))
      (cond
       ((eq mode 'until-success) (when r (throw 'nelisp--run-hook r)))
       ((eq mode 'until-failure) (unless r (throw 'nelisp--run-hook nil)))))
    nil))

(unless (fboundp 'nelisp--run-hook-value)
  (defun nelisp--run-hook-value (val args mode &optional hook)
    "Run hook value VAL against ARGS per MODE (`all' / `until-success' /
`until-failure') and return the MODE-appropriate result.  A `t' element
runs the DEFAULT value of HOOK (eval.c run_hook_with_args), skipping any
`t' inside it; without HOOK it runs VAL itself."
    (catch 'nelisp--run-hook
      (cond
       ((null val) (if (eq mode 'until-failure) t nil))
       ((not (nelisp--hook-list-p val))
        (nelisp--run-hook-call val args mode)
        nil)
       (t
        (let ((cur val))
          (while cur
            (let ((elt (car cur)))
              (if (eq elt t)
                  (let ((global (if hook (default-value hook) val)))
                    (if (not (nelisp--hook-list-p global))
                        (when global (nelisp--run-hook-call global args mode))
                      (let ((gcur global))
                        (while gcur
                          (unless (eq (car gcur) t)
                            (nelisp--run-hook-call (car gcur) args mode))
                          (setq gcur (cdr gcur))))))
                (nelisp--run-hook-call elt args mode)))
            (setq cur (cdr cur)))
          (if (eq mode 'until-failure) t nil)))))))

(unless (fboundp 'run-hooks)
  (defun run-hooks (&rest hooks)
    "Run each hook in HOOKS.  Each argument should be a symbol, a hook
variable; a void hook variable is treated as nil (a no-op), not an
error.  See `add-hook' for what a hook's value may be.

(fn &rest HOOKS)"
    (dolist (hook hooks)
      (nelisp--run-hook-value (if (boundp hook) (symbol-value hook) nil) nil 'all hook))
    nil))

(unless (fboundp 'run-hook-with-args)
  (defun run-hook-with-args (hook &rest args)
    "Run HOOK with the specified arguments ARGS.  The final return value
is unspecified, matching Emacs.  A void HOOK is a no-op.

(fn HOOK &rest ARGS)"
    (nelisp--run-hook-value (if (boundp hook) (symbol-value hook) nil) args 'all hook)
    nil))

(unless (fboundp 'run-hook-with-args-until-success)
  (defun run-hook-with-args-until-success (hook &rest args)
    "Run HOOK with ARGS, stopping at the first function that returns
non-nil, and return that value.  Return nil if all functions return
nil, if there are none to call, or if HOOK is void.

(fn HOOK &rest ARGS)"
    (nelisp--run-hook-value (if (boundp hook) (symbol-value hook) nil) args 'until-success hook)))

(unless (fboundp 'run-hook-with-args-until-failure)
  (defun run-hook-with-args-until-failure (hook &rest args)
    "Run HOOK with ARGS, stopping at the first function that returns
nil, and return nil.  Otherwise (all functions return non-nil, there
are none to call, or HOOK is void) return non-nil.

(fn HOOK &rest ARGS)"
    (nelisp--run-hook-value (if (boundp hook) (symbol-value hook) nil) args 'until-failure hook)))

;; ---------------------------------------------------------------------
;; map.el subset: map-elt / map-put! / map-delete / map-keys / map-values
;; / map-pairs / map-length / map-do / mapp, over alists, plists (Emacs
;; 27+ rule: a cons whose car is not itself a cons, i.e. not an alist
;; pair, is treated as a plist) and hash-tables.
;;
;; `map-put!' is the one place Emacs's own contract is NOT "always
;; mutate": measured against Emacs 30.1, `map-put!' on a PLAIN alist
;; VALUE (not a place `setf' can reassign) mutates in place -- via
;; `setcdr' on the matching pair -- only when KEY is already present.
;; Adding a NEW key to an alist means consing a new pair onto the
;; FRONT, which needs to replace the list's head; a bare function
;; cannot do that to its caller's variable, so Emacs signals
;; `map-not-inplace' rather than silently doing nothing (Emacs's own
;; docstring: "If it cannot [modify MAP in place], it signals the
;; `map-not-inplace' error.  To insert an element without modifying
;; MAP, use `map-insert'.").  A PLIST is different: a new key/value
;; pair can be NCONC'd onto the END of the existing cons chain, which
;; mutates the last cons's cdr and needs no new head -- so `map-put!'
;; on a plist never signals for a new key.  A hash-table always mutates
;; via `puthash' and never signals.  `map-put!' returns VALUE (the
;; third argument) in every non-signaling case -- not the map -- this
;; is Emacs's own documented return, not a shortcut taken here.
;;
;; `map-delete' is documented by Emacs itself as NOT reliably
;; destructive for a list-backed map: "if MAP is a list ... and you're
;; deleting the [element that empties it, e.g. the sole/first element],
;; the list isn't actually destructively modified ... So if you're
;; using this on a list, you have to say (setq map (map-delete map
;; key))".  This implementation takes Emacs at its documented word
;; instead of chasing the partial, position-dependent in-place splicing
;; its C-free `defun' does for other cases: alist/plist deletion here
;; always returns a new list and never mutates the original cons chain.
;; Every well-behaved caller was already going to reassign from the
;; return value per Emacs's own advice, so this is a documented
;; narrowing, not a functional gap.  Hash-table deletion mutates via
;; `remhash' and returns the (same) table, matching Emacs exactly.
(unless (get 'map-not-inplace 'error-conditions)
  (define-error 'map-not-inplace "Cannot modify map in-place"))

(unless (fboundp 'nelisp--plist-p)
  (defun nelisp--plist-p (val)
    "Return non-nil if VAL looks like a plist rather than an alist.
Emacs 27+'s map.el rule: a non-empty list is a plist when its first
element is not itself a cons (an alist's elements are (KEY . VALUE)
pairs, so an alist's CAR is always a cons)."
    (and (consp val) (not (consp (car val))))))

(unless (fboundp 'mapp)
  (defun mapp (map)
    "Return non-nil if MAP is a map (alist/plist, hash-table, array, ...).

(fn MAP)"
    (or (listp map) (hash-table-p map) (arrayp map))))

(unless (fboundp 'map-elt)
  (defun map-elt (map key &optional default testfn)
    "Look up KEY in MAP and return its associated value, or DEFAULT.
MAP is an alist, a plist, or a hash-table.  TESTFN, if non-nil, is used
in place of `equal' to compare KEY against an alist's/plist's keys (a
hash-table always uses its own `:test').

(fn MAP KEY &optional DEFAULT TESTFN)"
    (cond
     ((hash-table-p map) (gethash key map default))
     ((nelisp--plist-p map)
      (let ((cur map) (found nil) (result default))
        (while (and cur (not found))
          (if (funcall (or testfn #'eq) (car cur) key)
              (progn (setq result (cadr cur)) (setq found t))
            (setq cur (cddr cur))))
        result))
     (t
      (let ((cur map) (found nil) (result default))
        (while (and cur (not found))
          (if (funcall (or testfn #'equal) (caar cur) key)
              (progn (setq result (cdar cur)) (setq found t))
            (setq cur (cdr cur))))
        result)))))

(unless (fboundp 'map-put!)
  (defun map-put! (map key value &optional testfn)
    "Associate KEY with VALUE in MAP, modifying MAP in place, and return
VALUE.  Signals `map-not-inplace' when MAP is an alist and KEY is not
already present -- see the block comment above this section.

(fn MAP KEY VALUE &optional TESTFN)"
    (cond
     ((hash-table-p map) (puthash key value map))
     ((nelisp--plist-p map)
      (let ((cur map) (found nil))
        (while (and cur (not found))
          (if (funcall (or testfn #'eq) (car cur) key)
              (progn (setcar (cdr cur) value) (setq found t))
            (setq cur (cddr cur))))
        (unless found
          (let ((last map))
            (while (cddr last) (setq last (cddr last)))
            (setcdr (cdr last) (list key value))))))
     (t
      (let ((cur map) (found nil))
        (while (and cur (not found))
          (if (funcall (or testfn #'equal) (caar cur) key)
              (progn (setcdr (car cur) value) (setq found t))
            (setq cur (cdr cur))))
        (unless found (signal 'map-not-inplace (list map))))))
    value))

(unless (fboundp 'map-delete)
  (defun map-delete (map key &optional testfn)
    "Delete KEY from MAP and return the resulting map.
For a hash-table this mutates MAP (via `remhash') and returns MAP
itself.  For an alist/plist this ALWAYS returns a new list -- see the
block comment above this section for why that, not partial in-place
splicing, is the honest match for Emacs's own documented contract.

(fn MAP KEY &optional TESTFN)"
    (cond
     ((hash-table-p map) (remhash key map) map)
     ((nelisp--plist-p map)
      (let (acc (cur map))
        (while cur
          (if (funcall (or testfn #'eq) (car cur) key)
              (setq cur (cddr cur))
            (push (car cur) acc) (push (cadr cur) acc) (setq cur (cddr cur))))
        (nreverse acc)))
     (t
      (let (acc)
        (dolist (pair map)
          (unless (funcall (or testfn #'equal) (car pair) key) (push pair acc)))
        (nreverse acc))))))

(unless (fboundp 'map-keys)
  (defun map-keys (map)
    "Return the list of keys in MAP.

(fn MAP)"
    (cond
     ((hash-table-p map) (let (ks) (maphash (lambda (k _v) (push k ks)) map) (nreverse ks)))
     ((nelisp--plist-p map)
      (let (ks (cur map)) (while cur (push (car cur) ks) (setq cur (cddr cur))) (nreverse ks)))
     (t (mapcar #'car map)))))

(unless (fboundp 'map-values)
  (defun map-values (map)
    "Return the list of values in MAP.

(fn MAP)"
    (cond
     ((hash-table-p map) (let (vs) (maphash (lambda (_k v) (push v vs)) map) (nreverse vs)))
     ((nelisp--plist-p map)
      (let (vs (cur map)) (while cur (push (cadr cur) vs) (setq cur (cddr cur))) (nreverse vs)))
     (t (mapcar #'cdr map)))))

(unless (fboundp 'map-pairs)
  (defun map-pairs (map)
    "Return the elements of MAP as a list of (KEY . VALUE) pairs.

(fn MAP)"
    (cond
     ((hash-table-p map)
      (let (ps) (maphash (lambda (k v) (push (cons k v) ps)) map) (nreverse ps)))
     ((nelisp--plist-p map)
      (let (ps (cur map))
        (while cur (push (cons (car cur) (cadr cur)) ps) (setq cur (cddr cur)))
        (nreverse ps)))
     (t (copy-sequence map)))))

(unless (fboundp 'map-length)
  (defun map-length (map)
    "Return the number of elements in MAP.

(fn MAP)"
    (cond
     ((hash-table-p map) (hash-table-count map))
     ((nelisp--plist-p map) (/ (length map) 2))
     (t (length map)))))

(unless (fboundp 'map-do)
  (defun map-do (function map)
    "Call FUNCTION with two arguments KEY and VALUE for each element in MAP.

(fn FUNCTION MAP)"
    (cond
     ((hash-table-p map) (maphash function map))
     ((nelisp--plist-p map)
      (let ((cur map))
        (while cur (funcall function (car cur) (cadr cur)) (setq cur (cddr cur)))))
     (t (dolist (pair map) (funcall function (car pair) (cdr pair)))))
    nil))

;; ---- `read-string' / `read-from-minibuffer' batch semantics ----------
;; Mirror of the `scripts/nelisp-stdlib-prelude.el' definitions of the
;; same name (see that file for the Emacs 31.1 batch-mode measurements
;; this implements) -- same pattern as `buffer-substring-no-properties'
;; above: `(unless (fboundp ...))'-guarded so a host running this file
;; keeps its own real functions, and a standalone image that already
;; loaded the prelude keeps that copy.
(declare-function read-stdin-bytes "ext:nelisp-runtime" (nbytes))

(defvar nelisp--stdin-read-pending ""
  "Bytes drawn from stdin but not yet consumed by `read'/`read-string'.")

(unless (fboundp 'nelisp--stdin-read-line)
  (defun nelisp--stdin-read-line ()
    "Read one line from stdin, terminated by \\r, \\n, or EOF.
Return the line's text, never including the terminator.  Signal
`end-of-file' only when nothing at all -- no characters and no queued
terminator -- is available."
    (catch 'nelisp--stdin-line-done
      (while t
        (let* ((pending nelisp--stdin-read-pending)
               (term (string-match "[\r\n]" pending)))
          (if term
              (progn
                (setq nelisp--stdin-read-pending (substring pending (1+ term)))
                (throw 'nelisp--stdin-line-done (substring pending 0 term)))
            (let ((chunk (read-stdin-bytes 65536)))
              (if (null chunk)
                  (if (> (length pending) 0)
                      (progn
                        (setq nelisp--stdin-read-pending "")
                        (throw 'nelisp--stdin-line-done pending))
                    (signal 'end-of-file (list "Error reading from stdin")))
                (setq nelisp--stdin-read-pending (concat pending chunk))))))))))

(unless (fboundp 'nelisp--stdin-read-line-with-default)
  (defun nelisp--stdin-read-line-with-default (default-value)
    "Read one line via `nelisp--stdin-read-line', substituting DEFAULT-VALUE.
An empty line paired with a non-nil DEFAULT-VALUE answers DEFAULT-VALUE
\(its `car' when it is a list); anything else answers the line as read."
    (let ((line (nelisp--stdin-read-line)))
      (if (and (string= line "") default-value)
          (if (consp default-value) (car default-value) default-value)
        line))))

;; The two stdin helpers above are defined inside `unless' guards, which the
;; byte-compiler cannot see through; declare them so the callers below do
;; not add "not known to be defined" diagnostics to this file's ceiling
;; (tools/nelisp-lisp-compile-baseline.txt records 24; 5d4b6caef made 26).
(declare-function nelisp--stdin-read-line "nelisp-stdlib-misc")
(declare-function nelisp--stdin-read-line-with-default "nelisp-stdlib-misc")
(unless (fboundp 'read-string)
  (defun read-string (prompt &optional _initial-input _history default-value
                              _inherit-input-method)
    "Read a line of text from stdin, per Emacs's batch-mode semantics.
PROMPT is written to stdout first.  INITIAL-INPUT, HISTORY and
INHERIT-INPUT-METHOD are accepted for signature compatibility and have
no effect outside a real minibuffer."
    (princ prompt)
    (nelisp--stdin-read-line-with-default default-value)))

(unless (fboundp 'read-from-minibuffer)
  (defun read-from-minibuffer (prompt &optional _initial-contents _keymap read
                                       _history default-value
                                       _inherit-input-method)
    "Read from stdin, per Emacs's batch-mode semantics; see `read-string'.
INITIAL-CONTENTS, KEYMAP, HISTORY and INHERIT-INPUT-METHOD are accepted
for signature compatibility and have no effect outside a real
minibuffer.  When READ is non-nil, the resolved string is passed
through `read' and the Lisp object it produces is returned instead of
the string itself."
    (princ prompt)
    (let ((resolved (nelisp--stdin-read-line-with-default default-value)))
      (if read
          (car (read-from-string resolved))
        resolved))))

;; ---- segment 4: agent-host compat batch ------------------------------
;; Mirror of the `scripts/nelisp-stdlib-prelude.el' definitions of the
;; same names -- see that file for the fuller Emacs-31.1-measured
;; rationale each one carries.  Guarded the same way as every other
;; entry in this file: a host running this file for real keeps its own
;; builtins, and a standalone image that already loaded the prelude
;; keeps that copy.
;; Marker slice 1/2: mirror of the prelude's copy, same as every other
;; entry in this "segment 4" block -- a host running this file for real
;; keeps its own native `markerp', and a standalone image that already
;; loaded the prelude keeps THAT copy (the prelude loads first, so its
;; `(unless (fboundp 'markerp) ...)' already wins by the time this file
;; loads); this guarded copy only matters when this file is loaded
;; alone (byte-compile, standalone smoke targets that `--load' it
;; directly).  `nelisp-marker-p' is declared, not redefined, above (see
;; the "segment 4" header comment for why: it is one of the prelude-
;; only internal names this file forward-references).
(unless (fboundp 'markerp)
  (defun markerp (object)
    "Return non-nil if OBJECT is a marker; see the prelude's copy."
    (nelisp-marker-p object)))

(unless (fboundp 'file-remote-p)
  (defun file-remote-p (_filename &optional _identification _connected)
    "Always nil: this runtime has no remote-file (Tramp) support."
    nil))

(unless (fboundp 'special-mode)
  (define-derived-mode special-mode nil "Special"
    "Parent major mode from which special major modes should inherit.
See the prelude's copy for the full rationale (nil PARENT, ported
from Emacs 31.1's `simple.el')."
    (setq buffer-read-only t)))

;; feat/standalone-agent-segC-prelude item 4: same as the prelude's
;; copy -- see that file for the full rationale (real Emacs's own is a
;; native subr; this is exactly what `special-mode''s nil-PARENT
;; `define-derived-mode' expansion just above already generates).
(unless (fboundp 'fundamental-mode)
  (defun fundamental-mode ()
    "Major mode not specialized for anything in particular.
Other major modes are defined by comparison with this one.

(fn)"
    (interactive)
    (kill-all-local-variables)
    (setq major-mode 'fundamental-mode)
    (setq mode-name "Fundamental")
    (run-mode-hooks)))

(define-derived-mode clean-mode fundamental-mode "Clean"
  "A mode that removes all overlays and text properties."
  (kill-all-local-variables t)
  (let ((inhibit-read-only t))
    (dolist (overlay (overlays-in (point-min) (point-max)))
      (delete-overlay overlay))
    (set-text-properties (point-min) (point-max) nil)
    (setq-local yank-excluded-properties t)))


;; Doc 210: this minimal reader image (loaded standalone, with none of
;; the prelude's buffer/marker/overlay object model available -- see
;; `standalone-reader-intern-soft-smoke' et al. in the Makefile, which
;; `load' this file directly onto the bare ~175-builtin reader) still
;; has ordinary strings, so it can and should carry a real string-side
;; text-property store -- the OBJECT-is-a-buffer case has nothing to
;; store into here and stays a no-op, same as before.  This mirrors the
;; prelude's fix (search that file for "text-property engine (Doc
;; 210)") at a much smaller scale: no buffer/interval-splitting engine,
;; just the layered "most recent write wins" model direct string
;; text-property support actually needs, keyed on string identity.
(defvar nelisp--tp-string-properties (make-hash-table :test 'eq :weakness 'key)
  "STRING (by identity) -> its text-property interval list, 0-based.")
(defun nelisp--tp-plist-at (pos intervals)
  "Return the merged property list at POS across INTERVALS: for each
key, the value from the most recently added interval that mentions it
explicitly (`put-text-property' below always prepends a new,
single-prop interval rather than splitting existing ones, so the most
recently pushed entry for a given key is always the correct one)."
  (let (out seen)
    (dolist (iv intervals)
      (when (and (>= pos (nth 0 iv)) (< pos (nth 1 iv)))
        (let ((l (nth 2 iv)))
          (while l
            (unless (memq (car l) seen)
              (push (car l) seen)
              (push (cadr l) out) (push (car l) out))
            (setq l (cddr l))))))
    out))
(unless (fboundp 'propertize)
  (defun propertize (string &rest properties)
    "Return a copy of STRING with PROPERTIES set over its whole length."
    (let ((new (copy-sequence string)))
      (when properties
        (puthash new (list (list 0 (length new) properties))
                 nelisp--tp-string-properties))
      new)))
(unless (fboundp 'get-text-property)
  (defun get-text-property (pos prop &optional object)
    "Return PROP's value at POS in OBJECT, or nil.  Always nil when
OBJECT is a buffer or nil."
    (and (stringp object)
         (plist-get (nelisp--tp-plist-at
                      pos (gethash object nelisp--tp-string-properties))
                     prop))))
(unless (fboundp 'text-properties-at)
  (defun text-properties-at (pos &optional object)
    (and (stringp object)
         (nelisp--tp-plist-at pos (gethash object nelisp--tp-string-properties)))))
(unless (boundp 'buffer-file-coding-system)
  (defvar buffer-file-coding-system nil
    "See the prelude's copy for the full rationale."))
(unless (fboundp 'set-buffer-file-coding-system)
  (defun set-buffer-file-coding-system (coding-system &optional _nomodify
                                                        _force)
    "Record CODING-SYSTEM into `buffer-file-coding-system'; no conversion."
    (setq buffer-file-coding-system coding-system)))

(unless (boundp 'process-environment)
  (defvar process-environment nil
    "A list of \"VAR=VALUE\" strings.  On the standalone target (see the
prelude's copy) this is seeded from the real OS environment; nil here
is enough to keep code that only `let'-overrides it before spawning a
process from `void-variable'ing on a host that has not bound it yet."))
(unless (boundp 'command-line-args-left)
  (defvar command-line-args-left nil))
(unless (boundp 'shell-file-name)
  (defvar shell-file-name "/bin/sh"))
(unless (boundp 'temporary-file-directory)
  (defvar temporary-file-directory (or (getenv "TMPDIR") "/tmp")))

(unless (fboundp 'set-process-coding-system)
  (defun set-process-coding-system (_process &optional _decoding _encoding)
    "No-op; see the prelude's copy." nil))

;; Second batch, found only after the first rebuilt binary's census ran
;; further into the corpus and hit these -- see the prelude's copy for
;; each site.
;; `nelisp-point-max'/`nelisp-point-min' are defined much earlier in the
;; prelude (this file's counterpart); declared here purely for the
;; byte-compiler's benefit, same reason 5d4b6caef's two stdin helpers
;; needed `declare-function' (e32dc661e).  `nelisp--current-buffer' is
;; likewise a prelude-only dynamic variable.
(declare-function nelisp-point-max "nelisp-stdlib-prelude")
(declare-function nelisp-point-min "nelisp-stdlib-prelude")
(defvar nelisp--current-buffer)
(unless (fboundp 'buffer-size)
  (defun buffer-size (&optional buffer)
    "Same as the prelude's copy: `(- (point-max) (point-min))'."
    (let ((buf (or buffer nelisp--current-buffer)))
      (- (nelisp-point-max buf) (nelisp-point-min buf)))))

;; feat/standalone-agent-segC-prelude item 1: same as the prelude's
;; copy -- see that file for the full rationale and the two documented
;; divergences from real Emacs's buffer-multibyte-coercion behavior.
;; `nelisp--syscall-read-file'/`nelisp-point'/`nelisp-insert'/`nelisp-
;; goto-char' are prelude-only internal names, same category as
;; `nelisp-point-max'/`nelisp-point-min' above; declared for the same
;; reason.  `file-exists-p'/`expand-file-name'/`string-as-unibyte' are
;; real Emacs names (a host running this file for real, or a standalone
;; image that already loaded the prelude, already has them).
;; The standard buffer view is initialized by the genuine prelude provider.
(declare-function nelisp--env-globals-set-value "nelisp-stdlib-prelude" (symbol value))
(declare-function nelisp--syscall-read-file "nelisp-stdlib-prelude")
(declare-function nelisp-point "nelisp-stdlib-prelude")
(declare-function nelisp-insert "nelisp-stdlib-prelude")
(declare-function nelisp-goto-char "nelisp-stdlib-prelude")
(unless (fboundp 'insert-file-contents-literally)
  (defun insert-file-contents-literally (filename &optional _visit beg end
                                                   _replace)
    "Same as the prelude's copy.

(fn FILENAME &optional VISIT BEG END REPLACE)"
    (nelisp--check-string filename)
    (unless (file-exists-p filename)
      (signal 'file-missing
              (list "Opening input file" "No such file or directory"
                    (expand-file-name filename))))
    (let* ((bytes (or (nelisp--syscall-read-file filename t) ""))
           (total (length bytes))
           (b (if beg (max 0 (min beg total)) 0))
           (e (if end (max b (min end total)) total))
           (slice (substring bytes b e))
           (pos (nelisp-point nelisp--current-buffer)))
      (nelisp-insert slice nelisp--current-buffer)
      (nelisp-goto-char pos nelisp--current-buffer)
      (list (expand-file-name filename) (length slice)))))

;; Doc D1 item 2/3: same as the prelude's copy -- see that file for the
;; full rationale.  `nelisp-buffer-before-gap'/`nelisp-buffer-after-
;; gap'/`nelisp-buffer-modified'/`nelisp-buffer-markers'/`nelisp-
;; marker-p'/`nelisp-marker-position'/`nelisp-buffer--ambient'/`nelisp-
;; buffer--shift-overlays-on-insert'/`nelisp-buffer--shift-text-
;; properties-on-insert' are prelude-only internal names (the ported
;; Doc 13 buffer struct and its accessors), same category as `nelisp-
;; insert' above; declared for the same reason.  `make-hash-table'/
;; `gethash'/`puthash'/`char-to-string'/`unibyte-string'/`logand' are
;; real Emacs/native names already available in either load context.
(declare-function nelisp-buffer-before-gap "nelisp-stdlib-prelude")
(declare-function nelisp-buffer-after-gap "nelisp-stdlib-prelude")
(declare-function nelisp-buffer-modified "nelisp-stdlib-prelude")
(declare-function nelisp-buffer-markers "nelisp-stdlib-prelude")
(declare-function nelisp-marker-p "nelisp-stdlib-prelude")
(declare-function nelisp-marker-position "nelisp-stdlib-prelude")
(declare-function nelisp-buffer--ambient "nelisp-stdlib-prelude")
(declare-function nelisp-buffer--shift-overlays-on-insert "nelisp-stdlib-prelude")
(declare-function nelisp-buffer--shift-text-properties-on-insert "nelisp-stdlib-prelude")
;; NOTE: `declare-function' takes a plain symbol, not a `(setf NAME)'
;; spec (confirmed by direct test: it silently accepts the form but
;; does not suppress the warning) -- so the three `cl-defstruct'-
;; generated `setf' expanders this file's new code uses (`(setf
;; (nelisp-buffer-before-gap ...) ...)', `(setf (nelisp-buffer-modified
;; ...) ...)', `(setf (nelisp-marker-position ...) ...)') still warn
;; "not known to be defined" below and are absorbed into this file's
;; raised baseline count instead (see the commit message).
;; Forward references to names this same file defines further down,
;; inside `unless' guards the byte-compiler cannot see through -- same
;; reason `nelisp--coding-region-alias'/`nelisp--coding-region-emit'
;; needed this above, for the same-file case.
(declare-function nelisp--buffer-multibyte-p "nelisp-stdlib-misc")
(declare-function nelisp--char-arg-to-string "nelisp-stdlib-misc")
(declare-function nelisp-buffer--shift-markers-on-insert-before-markers "nelisp-stdlib-misc")
(declare-function nelisp-insert-before-markers "nelisp-stdlib-misc")

;; A plain top-level `defvar' (not wrapped in `unless (boundp ...)'):
;; `defvar' with a value already leaves an existing binding untouched,
;; so the wrapper is redundant for the one thing it would do here, and
;; leaving it off is what lets the byte-compiler recognize this as a
;; special-variable declaration for the reference inside `nelisp--
;; buffer-multibyte-p' below (wrapping it in `unless' hid it from that
;; recognition and produced a "reference to free variable" warning).
(defvar nelisp--buffer-multibyte-table (make-hash-table :test 'eq)
  "Same as the prelude's copy: BUFFER -> multibyte flag (t/nil);
absent means multibyte (t).")

(unless (fboundp 'nelisp--buffer-multibyte-p)
  (defun nelisp--buffer-multibyte-p (buffer)
    "Same as the prelude's copy."
    (gethash buffer nelisp--buffer-multibyte-table t)))

(unless (fboundp 'nelisp--char-arg-to-string)
  (defun nelisp--char-arg-to-string (char multibyte)
    "Same as the prelude's copy: MULTIBYTE non-nil converts CHAR via
`char-to-string'; MULTIBYTE nil truncates CHAR to its low 8 bits via
`unibyte-string' (Emacs's own real unibyte-buffer behavior, not a
range check -- see the prelude's copy for the Emacs-31.1 evidence)."
    (if multibyte
        (char-to-string char)
      (unibyte-string (logand char 255)))))

(unless (fboundp 'set-buffer-multibyte)
  (defun set-buffer-multibyte (flag)
    "Same as the prelude's copy: records FLAG for `insert'/`insert-
char'/`insert-before-markers'/`decode-coding-region' to consult; there
is no raw-8-bit pseudo-character scheme here to re-encode, so nothing
else changes."
    (puthash nelisp--current-buffer (and flag t) nelisp--buffer-multibyte-table)
    (nelisp--env-globals-set-value 'enable-multibyte-characters (and flag t))
    flag))

(unless (fboundp 'insert)
  (defun insert (&rest args)
    "Same as the prelude's copy: ARGS may mix strings and characters
(integers); an integer converts per `nelisp--char-arg-to-string';
anything else signals `wrong-type-argument char-or-string-p'."
    (let ((multibyte (nelisp--buffer-multibyte-p nelisp--current-buffer)))
      (dolist (a args)
        (nelisp-insert
         (cond
          ((stringp a) a)
          ((integerp a) (nelisp--char-arg-to-string a multibyte))
          (t (signal 'wrong-type-argument (list 'char-or-string-p a))))
         nelisp--current-buffer)))
    nil))

(unless (fboundp 'insert-char)
  (defun insert-char (character &optional count _inherit)
    "Same as the prelude's copy: insert COUNT (default 1) copies of
CHARACTER, converted like an integer argument to `insert' above.
INHERIT is accepted for signature compatibility only.

(fn CHARACTER &optional COUNT INHERIT)"
    (unless (integerp character)
      (signal 'wrong-type-argument (list 'characterp character)))
    (let ((n (or count 1)))
      (when (> n 0)
        (let* ((multibyte (nelisp--buffer-multibyte-p nelisp--current-buffer))
               (piece (nelisp--char-arg-to-string character multibyte)))
          (nelisp-insert (apply #'concat (make-list n piece))
                         nelisp--current-buffer))))
    nil))

(unless (fboundp 'nelisp-buffer--shift-markers-on-insert-before-markers)
  (defun nelisp-buffer--shift-markers-on-insert-before-markers (buf at inserted-len)
    "Same as the prelude's copy: a marker exactly AT the insertion
point always advances, regardless of its own `insertion-type'."
    (when (nelisp-buffer-markers buf)
      (maphash (lambda (m _v)
                 (when (nelisp-marker-p m)
                   (let ((pos (nelisp-marker-position m)))
                     (when (>= pos at)
                       (setf (nelisp-marker-position m) (+ pos inserted-len))))))
               (nelisp-buffer-markers buf)))))

(unless (fboundp 'nelisp-insert-before-markers)
  (defun nelisp-insert-before-markers (text &optional buf)
    "Same as the prelude's copy: like `nelisp-insert', but every marker
exactly at the insertion point advances past TEXT instead of consulting
its own `insertion-type'.  Settles any pending `goto-char' first, same
reason as `nelisp-insert' (both defined in `src/nelisp-buffer.el',
loaded alongside this file in the hosted image)."
    (unless (stringp text)
      (signal 'wrong-type-argument (list 'stringp text)))
    (let ((b (nelisp-buffer--ambient buf)))
      (nelisp-buffer--settle b))
    (let* ((b (nelisp-buffer--ambient buf))
           (before (nelisp-buffer-before-gap b))
           (at (1+ (length before)))
           (n (length text)))
      (setf (nelisp-buffer-before-gap b) (concat before text))
      (setf (nelisp-buffer-blen b) (+ (nelisp-buffer-blen b) n))
      (setf (nelisp-buffer-len b) (+ (nelisp-buffer-len b) n))
      (setf (nelisp-buffer-modified b) t)
      (nelisp-buffer--bump-tick b)
      (nelisp-buffer--shift-markers-on-insert-before-markers b at n)
      (nelisp-buffer--shift-overlays-on-insert b at n)
      (nelisp-buffer--shift-text-properties-on-insert b at n))
    nil))

(unless (fboundp 'insert-before-markers)
  (defun insert-before-markers (&rest args)
    "Same as the prelude's copy: like `insert', but every marker at the
insertion point ends up pointing after the inserted text."
    (let ((multibyte (nelisp--buffer-multibyte-p nelisp--current-buffer)))
      (dolist (a args)
        (nelisp-insert-before-markers
         (cond
          ((stringp a) a)
          ((integerp a) (nelisp--char-arg-to-string a multibyte))
          (t (signal 'wrong-type-argument (list 'char-or-string-p a))))
         nelisp--current-buffer)))
    nil))

(unless (boundp 'directory-files-no-dot-files-regexp)
  (defvar directory-files-no-dot-files-regexp "[^.]\\|\\.\\.\\."))
(unless (boundp 'shell-command-switch)
  (defvar shell-command-switch "-c"))
(unless (fboundp 'replace-match)
  (defun replace-match (newtext &optional _fixedcase _literal string subexp)
    "Same as the prelude's copy: no backreference expansion, no
case-fixing; STRING mode returns the edited copy, buffer mode edits
in place and returns nil."
    (let* ((n (or subexp 0))
           (b (match-beginning n))
           (e (match-end n)))
      (unless (and b e) (signal 'error (list "No match data, or match data corrupted")))
      (if string
          (concat (substring string 0 b) newtext (substring string e))
        (progn
          (goto-char b)
          (delete-region b e)
          (goto-char b)
          (insert newtext)
          nil)))))
(unless (fboundp 'pop-to-buffer)
  (defun pop-to-buffer (buffer-or-name &optional _action _norecord)
    "Same as the prelude's copy: `set-buffer', no display."
    (set-buffer buffer-or-name)))

;; Doc D1 follow-up: same fix as the prelude's copy -- a hash table and
;; a record both fell through this `cond' to the final `(t 'cons)'.
;; `hash-table-p'/`recordp'/`aref' are real Emacs names the byte-
;; compiler already knows, same category as the `hash-table-p' calls
;; already used elsewhere in this file (search for `alist-get'-style
;; map helpers above); no `declare-function' needed.
(unless (fboundp 'type-of)
  (defun type-of (x)
    "Same as the prelude's copy: a hash table reports `hash-table', a
record reports `(aref x 0)' verbatim (matching Emacs 31.1's own
`Ftype_of', including a non-symbol first slot), everything else is
composed from the native predicates as before."
    (cond
     ((null x) 'symbol)
     ((and (fboundp 'hash-table-p) (hash-table-p x)) 'hash-table)
     ((and (fboundp 'byte-code-function-p) (byte-code-function-p x))
      'byte-code-function)
     ((and (fboundp 'recordp) (recordp x)) (aref x 0))
     ((and (consp x) (eq (car x) 'closure)) 'interpreted-function)
     ((and (consp x) (eq (car x) 'builtin)) 'subr)
     ((and (fboundp 'subrp) (subrp x)) 'subr)
     ((consp x) 'cons)
     ((symbolp x) 'symbol)
     ((stringp x) 'string)
     ((integerp x) 'integer)
     ((floatp x) 'float)
     ((vectorp x) 'vector)
     ((and (fboundp 'bool-vector-p) (bool-vector-p x)) 'bool-vector)
     (t 'cons))))

;; `decode-time'/`encode-time'/`format-time-string'/`current-time-string':
;; proleptic-Gregorian civil calendar <-> days-since-epoch, adapted from
;; Howard Hinnant's `days_from_civil'/`civil_from_days' (public domain,
;; http://howardhinnant.github.io/date_algorithms.html), which is exact
;; for every year -- including years before 1970 and negative years --
;; because the leap rule (divisible by 4, not by 100 unless by 400) falls
;; out of the era/year-of-era split rather than a table.  Verified byte
;; for byte against Emacs 31.1 across 11+ fixed epoch values (spanning a
;; leap day, the 1999/2000 year boundary and pre-2000 dates) and every
;; directive below, in both directions of `decode-time'/`encode-time'.
;;
;; Before this, `format-time-string' was `(defun format-time-string
;; (&rest _args) "1970-01-01")' -- a stub that always answered the same
;; string regardless of TIME or FORMAT-STRING -- and `decode-time'/
;; `encode-time' were void.
;;
;; NOT SUPPORTED (signals rather than silently answering something
;; plausible): the FORM argument to `decode-time' (SEC is always an
;; integer, never a sub-second Lisp timestamp); sub-microsecond
;; precision (no picosecond source exists in this runtime); the
;; two-digit pivot-year shorthand `encode-time' accepts for YEAR < 100;
;; calendars other than the proleptic Gregorian one Emacs itself now
;; defaults to; locale-dependent directives (`%a'/`%b' are always the
;; fixed English abbreviations, which is what this runtime's "C" locale
;; always presents anyway); DST for local time (`ZONE' nil reads a fixed
;; UTC offset from a `TZ' environment variable in the POSIX
;; "NAME[+-]H[:MM]" shape -- e.g. "JST-9" -- with no timezone database
;; and no daylight-time rule; an unset or unparseable `TZ' falls back to
;; UTC); any `format-time-string' directive other than `%Y %m %d %H %M
;; %S %y %e %b %a %T %F %s %z %N %%', which signals an error instead of
;; passing the text through unexpanded; and any `ZONE' shape other than
;; nil/t/an integer (also treated as UTC rather than rejected, since
;; `current-time-zone'-style zone lists are not modelled at all).
(declare-function nelisp--tm-fdiv "nelisp-stdlib-misc")
(declare-function nelisp--tm-days-from-civil "nelisp-stdlib-misc")
(declare-function nelisp--tm-civil-from-days "nelisp-stdlib-misc")
(declare-function nelisp--tm-pad "nelisp-stdlib-misc")
(declare-function nelisp--tm-pad-space "nelisp-stdlib-misc")
(declare-function nelisp--tm-tz-env-offset "nelisp-stdlib-misc")
(declare-function nelisp--tm-zone-offset "nelisp-stdlib-misc")
(declare-function nelisp--tm-unpack "nelisp-stdlib-misc")
(declare-function nelisp--tm-dayname "nelisp-stdlib-misc")
(declare-function nelisp--tm-monthname "nelisp-stdlib-misc")

(unless (fboundp 'nelisp--tm-fdiv)
  (defun nelisp--tm-fdiv (x y)
    "Floor division X/Y toward negative infinity (Y a positive integer)."
    (let* ((q (/ x y)) (r (- x (* q y))))
      (if (< r 0) (1- q) q))))

(unless (fboundp 'nelisp--tm-days-from-civil)
  (defun nelisp--tm-days-from-civil (y m d)
    "Days since 1970-01-01 for proleptic-Gregorian Y-M-D (M 1-12).
Howard Hinnant's `days_from_civil', exact for every year including
negative ones; see the header comment above this block."
    (let* ((y (if (<= m 2) (1- y) y))
           (era (nelisp--tm-fdiv (if (>= y 0) y (- y 399)) 400))
           (yoe (- y (* era 400)))
           (mshift (if (> m 2) -3 9))
           (doy (+ (nelisp--tm-fdiv (+ (* 153 (+ m mshift)) 2) 5)
                   (1- d)))
           (doe (+ (* yoe 365)
                   (nelisp--tm-fdiv yoe 4)
                   (- (nelisp--tm-fdiv yoe 100))
                   doy)))
      (+ (* era 146097) doe -719468))))

(unless (fboundp 'nelisp--tm-civil-from-days)
  (defun nelisp--tm-civil-from-days (z)
    "(YEAR MONTH DAY) for Z days since the epoch (inverse of
`nelisp--tm-days-from-civil')."
    (let* ((z (+ z 719468))
           (era (nelisp--tm-fdiv (if (>= z 0) z (- z 146096)) 146097))
           (doe (- z (* era 146097)))
           (yoe (nelisp--tm-fdiv
                 (- (+ doe (- (nelisp--tm-fdiv doe 1460))
                       (nelisp--tm-fdiv doe 36524))
                    (nelisp--tm-fdiv doe 146096))
                 365))
           (y (+ yoe (* era 400)))
           (doy (- doe (+ (* 365 yoe)
                          (nelisp--tm-fdiv yoe 4)
                          (- (nelisp--tm-fdiv yoe 100)))))
           (mp (nelisp--tm-fdiv (+ (* 5 doy) 2) 153))
           (d (+ (- doy (nelisp--tm-fdiv (+ (* 153 mp) 2) 5)) 1))
           (m (+ mp (if (< mp 10) 3 -9))))
      (list (+ y (if (<= m 2) 1 0)) m d))))

(unless (fboundp 'nelisp--tm-pad)
  (defun nelisp--tm-pad (n width)
    "Zero-pad non-negative integer N to WIDTH digits (wider if needed)."
    (let* ((s (number-to-string n)) (len (length s)))
      (if (< len width) (concat (make-string (- width len) ?0) s) s))))

(unless (fboundp 'nelisp--tm-pad-space)
  (defun nelisp--tm-pad-space (n width)
    "Space-pad non-negative integer N to WIDTH columns (wider if needed)."
    (let* ((s (number-to-string n)) (len (length s)))
      (if (< len width) (concat (make-string (- width len) ?\s) s) s))))

(unless (fboundp 'nelisp--tm-tz-env-offset)
  (defun nelisp--tm-tz-env-offset ()
    "Best-effort fixed UTC offset in seconds from `TZ'.
Reads only the leading NAME[+-]H[:MM] STD field of the POSIX `TZ'
syntax (POSIX sign convention: the number is how far WEST of UTC the
zone is, so the UTC offset is its negation).  DST rules are not
parsed.  Returns nil when `TZ' is unset or does not match."
    (let ((tz (getenv "TZ")))
      (when (and tz
                 (string-match
                  "\\`[A-Za-z]+\\([+-]?[0-9]+\\)\\(?::\\([0-9]+\\)\\)?"
                  tz))
        (let* ((hh (string-to-number (match-string 1 tz)))
               (mm-str (match-string 2 tz))
               (mm (if mm-str (string-to-number mm-str) 0))
               (mag (+ (* (abs hh) 3600) (* mm 60))))
          (- (if (< hh 0) (- mag) mag)))))))

(unless (fboundp 'nelisp--tm-zone-offset)
  (defun nelisp--tm-zone-offset (zone)
    "Resolve ZONE (nil, t, or an integer) to a UTC offset in seconds.
nil means local time: a fixed offset read from `TZ' (see
`nelisp--tm-tz-env-offset'), or UTC if that is unavailable.  Any other
ZONE shape (a string, or the (OFFSET NAME ...) list Emacs also
accepts) is not supported and is treated as UTC."
    (cond
     ((integerp zone) zone)
     ((eq zone t) 0)
     ((null zone) (or (nelisp--tm-tz-env-offset) 0))
     (t 0))))

(unless (fboundp 'nelisp--tm-unpack)
  (defun nelisp--tm-unpack (time)
    "Return (SECONDS . NANOSECONDS), both integers, for timestamp TIME.
Accepts nil (current time), an integer, a float, the legacy `(HIGH LOW
&optional USEC PSEC)' list `current-time' returns, and the `(TICKS
. HZ)' cons.  Precision finer than a microsecond does not exist as an
input in this runtime, so NANOSECONDS is a multiple of 1000 except
when TIME is already a `(TICKS . HZ)' pair with HZ > 1000000."
    (cond
     ((null time) (nelisp--tm-unpack (current-time)))
     ((integerp time) (cons time 0))
     ((floatp time)
      (let ((secs (floor time)))
        (cons secs (round (* (- time secs) 1000000000)))))
     ((and (consp time) (integerp (car time)) (integerp (cdr time)))
      (let* ((ticks (car time)) (hz (cdr time))
             (secs (nelisp--tm-fdiv ticks hz))
             (rem (- ticks (* secs hz))))
        (cons secs (round (* (/ (float rem) hz) 1000000000)))))
     ((consp time)
      (let ((high (nth 0 time)) (low (nth 1 time))
            (usec (or (nth 2 time) 0)) (psec (or (nth 3 time) 0)))
        (cons (+ (* high 65536) low) (+ (* usec 1000) (/ psec 1000)))))
     (t (signal 'wrong-type-argument (list 'nelisp--tm-unpack time))))))

(unless (fboundp 'nelisp--tm-dayname)
  (defun nelisp--tm-dayname (dow)
    "Fixed English 3-letter abbreviation for DOW (0 = Sunday)."
    (aref ["Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"] dow)))

(unless (fboundp 'nelisp--tm-monthname)
  (defun nelisp--tm-monthname (m)
    "Fixed English 3-letter abbreviation for month M (1-12)."
    (aref ["" "Jan" "Feb" "Mar" "Apr" "May" "Jun"
           "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"]
          m)))

(unless (fboundp 'decode-time)
  (defun decode-time (&optional time zone _form)
    "Decode TIME (default now) into (SEC MINUTE HOUR DAY MONTH YEAR DOW
DST UTCOFF).  ZONE: t = UTC, an integer = that many seconds east of
UTC, nil = local time (see `nelisp--tm-zone-offset').  DST is always
nil (no DST database).  FORM is accepted and ignored: SEC is always an
integer."
    (let* ((ts (nelisp--tm-unpack time))
           (secs (car ts))
           (zoff (nelisp--tm-zone-offset zone))
           (total (+ secs zoff))
           (days (nelisp--tm-fdiv total 86400))
           (sod (- total (* days 86400)))
           (hh (/ sod 3600)) (mi (/ (mod sod 3600) 60)) (ss (mod sod 60))
           (ymd (nelisp--tm-civil-from-days days))
           (dow (mod (+ days 4) 7)))
      (list ss mi hh (nth 2 ymd) (nth 1 ymd) (nth 0 ymd) dow nil zoff))))

(unless (fboundp 'encode-time)
  (defun encode-time (&rest args)
    "Encode a decoded time back into an integer count of seconds since
the epoch.  Two call shapes, matching Emacs: a single decoded-time list
as `decode-time' returns (its ninth element, if non-nil, is used as
the zone); or SEC MINUTE HOUR DAY MONTH YEAR &optional ZONE.  YEAR is
always taken literally (the two-digit pivot-year shorthand is not
supported)."
    (let (sec minute hour day month year zone)
      (if (and (= (length args) 1) (consp (car args)))
          (let ((l (car args)))
            (setq sec (nth 0 l) minute (nth 1 l) hour (nth 2 l)
                  day (nth 3 l) month (nth 4 l) year (nth 5 l)
                  zone (nth 8 l)))
        (setq sec (nth 0 args) minute (nth 1 args) hour (nth 2 args)
              day (nth 3 args) month (nth 4 args) year (nth 5 args)
              zone (nth 6 args)))
      (let* ((zoff (nelisp--tm-zone-offset zone))
             (days (nelisp--tm-days-from-civil year month day))
             (total (+ (* days 86400) (* hour 3600) (* minute 60) sec)))
        (- total zoff)))))

(unless (fboundp 'format-time-string)
  (defun format-time-string (format-string &optional time zone)
    "Format TIME (default now) per FORMAT-STRING, roughly like C
strftime.  ZONE is as in `decode-time'.  Supported directives: `%Y %m
%d %H %M %S %y %e %b %a %T %F %s %z %N %%'.  `%a'/`%b' are always the
fixed English abbreviations (there is no locale database here).  `%z'
assumes ZONE has no non-integer-minute remainder.  Any other directive
signals an error rather than passing text through unexpanded."
    (let* ((ts (nelisp--tm-unpack time))
           (secs (car ts)) (nsec (cdr ts))
           (zoff (nelisp--tm-zone-offset zone))
           (total (+ secs zoff))
           (days (nelisp--tm-fdiv total 86400))
           (sod (- total (* days 86400)))
           (hh (/ sod 3600)) (mi (/ (mod sod 3600) 60)) (ss (mod sod 60))
           (ymd (nelisp--tm-civil-from-days days))
           (year (nth 0 ymd)) (month (nth 1 ymd)) (day (nth 2 ymd))
           (dow (mod (+ days 4) 7))
           (len (length format-string)) (i 0) (out nil))
      (while (< i len)
        (let ((c (aref format-string i)))
          (if (and (= c ?%) (< (1+ i) len))
              (let ((d (aref format-string (1+ i))))
                (push
                 (cond
                  ((= d ?Y) (number-to-string year))
                  ((= d ?y) (nelisp--tm-pad (mod year 100) 2))
                  ((= d ?m) (nelisp--tm-pad month 2))
                  ((= d ?d) (nelisp--tm-pad day 2))
                  ((= d ?e) (nelisp--tm-pad-space day 2))
                  ((= d ?H) (nelisp--tm-pad hh 2))
                  ((= d ?M) (nelisp--tm-pad mi 2))
                  ((= d ?S) (nelisp--tm-pad ss 2))
                  ((= d ?b) (nelisp--tm-monthname month))
                  ((= d ?a) (nelisp--tm-dayname dow))
                  ((= d ?T)
                   (concat (nelisp--tm-pad hh 2) ":"
                           (nelisp--tm-pad mi 2) ":"
                           (nelisp--tm-pad ss 2)))
                  ((= d ?F)
                   (concat (number-to-string year) "-"
                           (nelisp--tm-pad month 2) "-"
                           (nelisp--tm-pad day 2)))
                  ((= d ?s) (number-to-string secs))
                  ((= d ?z)
                   (concat (if (< zoff 0) "-" "+")
                           (nelisp--tm-pad (/ (abs zoff) 3600) 2)
                           (nelisp--tm-pad (/ (mod (abs zoff) 3600) 60) 2)))
                  ((= d ?N) (nelisp--tm-pad nsec 9))
                  ((= d ?%) "%")
                  (t (error
                      "format-time-string: unsupported directive %%%c \
(supported: Y m d H M S y e b a T F s z N %%%%)"
                      d)))
                 out)
                (setq i (+ i 2)))
            (progn (push (char-to-string c) out) (setq i (1+ i))))))
      (apply #'concat (nreverse out)))))

(unless (fboundp 'current-time-string)
  (defun current-time-string (&optional time zone)
    "Return a string like \"Thu Jan  1 09:00:00 1970\" for TIME/ZONE."
    (format-time-string "%a %b %e %H:%M:%S %Y" time zone)))

;; fix/cl-letf-non-literal-place: the previous body read the symbol out
;; of PLACE's own source text via `(cadr (cadr place))', i.e. it assumed
;; `(symbol-function 'sym)'/`(symbol-value 'sym)' with a literally quoted
;; symbol.  `(let ((c 'foo)) (cl-letf (((symbol-function c) ...)) ...))'
;; -- PLACE-EXPR a variable rather than a quoted symbol -- made `(cadr
;; place)' the symbol `c' itself, and `(cadr c)' then signalled
;; `wrong-type-argument listp c' instead of reading through to `foo'.
;; The fix evaluates PLACE-EXPR once into a save slot at run time (`s' in
;; the `let' below) instead of reading it at macroexpansion time, which
;; also covers the literal-quoted-symbol case unchanged (evaluating
;; `'foo' still yields `foo').
(unless (fboundp 'cl-letf)
  (defmacro cl-letf (bindings &rest body)
    "Temporarily bind each generalized PLACE in BINDINGS to VAL, restore
on exit. `(symbol-function PLACE-EXPR)' and `(symbol-value
PLACE-EXPR)' evaluate PLACE-EXPR once to find which symbol to rebind --
it need not be a literal quoted symbol.  Any other PLACE must be a
plain variable (it goes through `setq')."
    (let ((saves nil) (sets nil) (restores nil))
      (dolist (b bindings)
        (let ((place (car b)) (val (cadr b)) (sv (gensym)))
          (cond
           ((and (consp place) (eq (car place) 'symbol-value))
            (let ((sym-expr (cadr place)))
              (push `(,sv (let ((s ,sym-expr)) (cons s (symbol-value s))))
                    saves)
              (push `(set (car ,sv) ,val) sets)
              (push `(set (car ,sv) (cdr ,sv)) restores)))
           ((and (consp place) (eq (car place) 'symbol-function))
            (let ((sym-expr (cadr place)))
              (push `(,sv (let ((s ,sym-expr))
                            (cons s (and (fboundp s) (symbol-function s)))))
                    saves)
              (push `(fset (car ,sv) ,val) sets)
              (push `(if (cdr ,sv)
                         (fset (car ,sv) (cdr ,sv))
                       (fmakunbound (car ,sv)))
                    restores)))
           (t
            (push `(,sv ,place) saves)
            (push `(setq ,place ,val) sets)
            (push `(setq ,place ,sv) restores)))))
      `(let ,(nreverse saves)
         (unwind-protect (progn ,@(nreverse sets) ,@body)
           ,@(nreverse restores))))))

;; `nelisp--setf-1' recurses into itself from inside its own `unless'
;; guard, which the byte-compiler does not treat as a forward
;; definition of itself; `nelisp--setf-place-macro-p' and
;; `nelisp-cl-macros--accessor-info' are real names this file does
;; not define (`nelisp-stdlib-prelude'/`nelisp-cl-macros' do) --
;; declared for the same reason `nelisp--check-string' and friends
;; above are not, i.e. to avoid adding new diagnostics to this
;; file's baseline.
(declare-function nelisp--setf-1 "nelisp-stdlib-misc")
(declare-function nelisp--setf-place-macro-p "nelisp-stdlib-prelude")
(defvar nelisp-cl-macros--accessor-info)
(unless (fboundp 'nelisp--setf-1)
  (defun nelisp--setf-1 (place val)
    "Return the assignment form realising `(setf PLACE VAL)'.  See `setf'.
  Doc 156: adds `(get S P)' → `put', `(gethash K H)' → `puthash',
  `(alist-get K A)' → assq update/prepend, and macro-place expansion (so a
  generalized place defined as a macro, e.g. cl-generic's `(cl--generic NAME)'
  = `(get NAME ...)', is recursively re-dispatched).  These let cl-generic and
  other gv-using libraries load/run on the bare reader."
    (cond
     ((symbolp place) (list 'setq place val))
     ((and (consp place) (eq (car place) 'car))
      (list 'setcar (cadr place) val))
     ((and (consp place) (eq (car place) 'cdr))
      (list 'setcdr (cadr place) val))
     ((and (consp place) (eq (car place) 'aref))
      (list 'aset (cadr place) (caddr place) val))
     ((and (consp place) (eq (car place) 'nth))
      (list 'setcar (list 'nthcdr (cadr place) (caddr place)) val))
     ;; Doc segI: `(setf (elt SEQ N) VAL)' is Emacs's `elt' generalized
     ;; place (gv.el: `(if (listp seq) (setcar (nthcdr n seq) val) (aset
     ;; seq n val))'), needed once vendored `cl-seq.el' loads for real --
     ;; `cl-substitute'/`cl-nsubstitute' assign through it.  SEQ/N are
     ;; evaluated once each into temporaries so a place with side effects
     ;; (an accessor call, not just a variable) is not evaluated twice.
     ((and (consp place) (eq (car place) 'elt))
      (let ((seq-sym (make-symbol "setf-elt-seq"))
            (n-sym (make-symbol "setf-elt-n")))
        (list 'let (list (list seq-sym (cadr place)) (list n-sym (caddr place)))
              (list 'if (list 'listp seq-sym)
                    (list 'setcar (list 'nthcdr n-sym seq-sym) val)
                    (list 'aset seq-sym n-sym val)))))
     ;; Doc segI: `(setf (decoded-time-SLOT TIME) VAL)' places for the
     ;; nine hand-written `decoded-time-*' accessors defined above.  Each
     ;; is positional `(setcar (nthcdr N time) val)' against the same
     ;; `:type list' layout the readers use -- needed because vendored
     ;; `time-date.el's `decoded-time-add' assigns through these places,
     ;; not just reads them (e.g. `(cl-incf (decoded-time-year time)
     ;; (decoded-time-year delta))').
     ;; `nelisp--decoded-time-accessor-index' is the index table defined
     ;; next to the accessors.
     ((and (consp place) (symbolp (car place))
           (assq (car place) nelisp--decoded-time-accessor-index))
      (list 'setcar
            (list 'nthcdr
                  (cdr (assq (car place) nelisp--decoded-time-accessor-index))
                  (cadr place))
            val))
     ((and (consp place) (eq (car place) 'get))
      (cons 'put (append (cdr place) (list val))))
     ((and (consp place) (eq (car place) 'gethash))
      (list 'puthash (cadr place) val (caddr place)))
     ((and (consp place) (eq (car place) 'alist-get))
      (let ((k (cadr place)) (a (caddr place)) (cell (make-symbol "setf-cell")))
        (list 'let (list (list cell (list 'assq k a)))
              (list 'if cell (list 'setcdr cell val)
                    (nelisp--setf-1 a (list 'cons (list 'cons k val) a))))))
     ;; `void-function'/"setf: unsupported place" pair on the ~80-file
     ;; census (16 hits: `plist-get' places; 2 more for `symbol-function',
     ;; counted separately below): `(setf (plist-get PLIST PROP) VAL)' is
     ;; Emacs's `(setq PLIST (plist-put PLIST PROP VAL))' -- it assigns
     ;; back into the PLIST place itself, not into some cell already
     ;; inside it, because `plist-put' may need to CONS a brand-new
     ;; leading pair when PROP is not yet present (unlike `alist-get'
     ;; just above, which can often `setcdr' an existing cell in place).
     ;; PLIST is therefore re-dispatched through `nelisp--setf-1', the
     ;; same recursion `alist-get' already uses on its own A argument, so
     ;; this also works when PLIST is itself a settable place and not
     ;; only a bare variable -- though every call in this census's corpus
     ;; (../nelisp-agent/lisp/nl-agent-training-runner.el and others) is
     ;; the plain-variable case.
     ((and (consp place) (eq (car place) 'plist-get))
      (let ((plist-place (cadr place)) (prop (caddr place)))
        (nelisp--setf-1 plist-place (list 'plist-put plist-place prop val))))
     ;; `(setf (symbol-function SYM) VAL)' = `(fset SYM VAL)', Emacs's own
     ;; documented equivalence.  `cl-letf' (above, in this same file) already
     ;; treats a `(symbol-function SYM)' place as save/restore-able via
     ;; `fset'/`symbol-function' for exactly this reason; this is the same
     ;; equivalence for `setf'.
     ((and (consp place) (eq (car place) 'symbol-function))
      (list 'fset (cadr place) val))
     ((and (consp place) (symbolp (car place))
           (get (car place) 'cl-simple-setter))
      (cons 'funcall
            (cons (list 'quote (get (car place) 'cl-simple-setter))
                  (append (cdr place) (list val)))))
     ((and (consp place) (symbolp (car place))
           (get (car place) 'cl-struct-setter))
      (list 'funcall
            (list 'quote (get (car place) 'cl-struct-setter))
            (cadr place)
            val))
     ((and (consp place) (symbolp (car place))
           (assq (car place) nelisp-cl-macros--accessor-info))
      (list 'nelisp--record-set (cadr place)
            (cdr (assq (car place) nelisp-cl-macros--accessor-info))
            val))
     ;; GNU gv.el's `if' and `progn' places: assign through whichever branch
     ;; TEST selects (ELSE forms as an implicit `progn' whose last form is
     ;; the place).  bytecomp.el pushes onto one: `(push var (if assignment
     ;; byte-compile-free-assignments byte-compile-free-references))'.
     ((and (consp place) (eq (car place) 'if))
      (list 'if (cadr place)
            (nelisp--setf-1 (caddr place) val)
            (nelisp--setf-1 (cons 'progn (cdddr place)) val)))
     ((and (consp place) (eq (car place) 'progn))
      (if (cddr place)
          (append (cons 'progn (butlast (cdr place)))
                  (list (nelisp--setf-1 (car (last place)) val)))
        (nelisp--setf-1 (cadr place) val)))
     ((and (consp place) (nelisp--setf-place-macro-p (car place)))
      (nelisp--setf-1 (macroexpand-1 place) val))
     ;; fix/setf-cxxxr-places: `(setf (plist-get (cadr (plist-get x
     ;; :trajectory)) :step) 1)' signalled "setf: unsupported place cadr"
     ;; -- `cadr'/`caddr'/... (the `c[ad]{2,4}r' family, 2-4 `a'/`d'
     ;; letters) fell through to the catch-all below, even though each
     ;; one is just a composition of the `car'/`cdr' places already
     ;; handled above.  `(cadr X)' is `(car (cdr X))'; peeling the FIRST
     ;; letter off gives the outermost car/cdr assignment, and the
     ;; remaining letters, re-wrapped as a (shorter) `cXXXr' GETTER call
     ;; on X, become that assignment's target argument -- e.g. `(setf
     ;; (caddr x) v)' decomposes to `(setcar (cddr x) v)', bottoming out
     ;; in the plain `car'/`cdr' base cases above once only one letter is
     ;; left. This is a read (getter), not a further setf place, so one
     ;; decomposition step is all that is needed per call.
     ((and (consp place) (symbolp (car place))
           (string-match "\\`c\\([ad]\\{2,4\\}\\)r\\'"
                         (symbol-name (car place))))
      (let* ((letters (match-string 1 (symbol-name (car place))))
             (first (aref letters 0))
             (rest (substring letters 1))
             (inner-accessor (intern (concat "c" rest "r")))
             (arg (cadr place)))
        (nelisp--setf-1 (list (if (eq first ?a) 'car 'cdr)
                              (list inner-accessor arg))
                        val)))
     ;; GNU gv.el:108-120 supports an accessor whose setter is defined later.
     ((consp place)
      (unless (featurep 'gv)
        (let ((nelisp-gv-original-setf (symbol-function 'setf)))
          (unwind-protect (require 'gv)
            (fset 'setf nelisp-gv-original-setf))))
      (gv-get place (lambda (_getter setter) (funcall setter val))))
     (t
      (signal 'error
              (list "setf: unsupported place"
                    (and (consp place) (car place))))))))

(unless (fboundp 'setf)
  (defmacro setf (&rest pairs)
    "Generalised assignment macro (NeLisp minimal).
  Each pair PLACE VAL assigns VAL to PLACE.  Supported PLACE shapes:
    - SYMBOL                 → `(setq SYMBOL VAL)'
    - (car X)  / (cdr X)     → `(setcar X VAL)' / `(setcdr X VAL)'
    - (aref V I) / (nth I L) → `(aset V I VAL)' / `(setcar (nthcdr I L) VAL)'
    - (get S P)              → `(put S P VAL)'
    - (gethash K H)          → `(puthash K VAL H)'
    - (alist-get K A)        → assq-update or prepend `(K . VAL)'
    - (ACCESSOR REC)         where ACCESSOR is a registered cl-defstruct
                              slot accessor → `(nelisp--record-set REC I VAL)'
    - registered simple / struct setter → calls the setter
    - a MACRO place          → macroexpand and re-dispatch
  Other shapes signal a host `error' at expand time (see `nelisp--setf-1')."
    (when (null pairs) (signal 'error (list "setf: empty body")))
    (let ((forms nil))
      (while pairs
        (push (nelisp--setf-1 (car pairs) (cadr pairs)) forms)
        (setq pairs (cdr (cdr pairs))))
      (if (cdr forms)
          (cons 'progn (nreverse forms))
        (car forms)))))

;; This compiles nothing: the one caller in the corpus only needs a
;; `functionp' result back (it byte-compiles a callback purely to make
;; a later `funcall' faster, and never inspects what came back), so
;; answering the input unchanged -- resolved to its function cell when
;; it is a symbol, matching what `byte-compile' itself returns for a
;; symbol argument -- is enough. `void-function' otherwise reached
;; ordinary code that never even asked for optimisation.
;; No `byte-compile' here, deliberately.  Segment F added a stub that
;; returned its argument, and that made every `(fboundp 'byte-compile)'
;; capability probe answer yes: packages/nl-prelude/test's
;; `nl-prelude-match-warning-fails-compile-gate' branches on exactly that
;; probe -- "skipped on standalone, which has no byte compiler" -- so it
;; took the host branch and failed, turning the extras tier red on CI run
;; 35545199914.  A stub that answers a capability question with a lie is
;; worse than the `void-function' it replaces; the one consumer that wanted
;; a functionp back (nelisp-agent's trajectory test) fails honestly instead.

;; This only reads VARIABLE's value while BUFFER is current -- it does
;; not give VARIABLE a value that is local TO buffer-local-value's own
;; buffer if there isn't one already, unlike `make-local-variable'/
;; `setq-local' making the binding itself per-buffer.  Those are a
;; separate, unimplemented subsystem this one function does not
;; attempt (`setq-local' here is presently only an alias for `setq').
(unless (fboundp 'buffer-local-value)
  (defvar nelisp-stdlib-misc--original-buffer-local-value
  (and (fboundp 'buffer-local-value)
       (symbol-function 'buffer-local-value)))
(defun buffer-local-value (&rest arguments)
  "Return VARIABLE's value in BUFFER, as if BUFFER were current.
Does not itself make VARIABLE buffer-local (see the commentary above
this definition)."
  (unless (= (length arguments) 2)
    (signal 'wrong-number-of-arguments
            (list nelisp-stdlib-misc--original-buffer-local-value
                  (length arguments))))
  (let ((variable (car arguments))
        (buffer (cadr arguments)))
    (with-current-buffer buffer (symbol-value variable)))))

;; Doc segI (vendor-emacs-lisp), Phase 3: the hand-written `rx'/
;; `rx-to-string' subset that used to live here (and its `rx--tr-*'
;; helpers) is deleted.  `rx' is now the real, vendored
;; vendor/emacs-lisp/emacs-lisp/rx.el, `require'd once at the end of
;; `nelisp-standalone--reader-repl-prelude-source' (after `load-path'
;; gains `vendor/emacs-lisp') so every existing unconditional call site
;; keeps working without a `(require 'rx)' of its own -- matching real
;; Emacs, where `rx' is preloaded.  See vendor/README.md.

(defun abbrev-table-get (&rest arguments)
  "Get PROP from abbrev TABLE."
  (unless (= (length arguments) 2)
    (signal 'wrong-number-of-arguments (list '(2 . 2) (length arguments))))
  (let ((sym (intern-soft "" (car arguments))))
    (if sym (get sym (cadr arguments)))))
(defun abbrev-table-put (&rest arguments)
  "Set PROP to VALUE in abbrev TABLE."
  (unless (= (length arguments) 3)
    (signal 'wrong-number-of-arguments (list '(3 . 3) (length arguments))))
  (put (intern "" (car arguments)) (cadr arguments) (nth 2 arguments)))
(defun make-abbrev-table (&rest arguments)
  "Create an empty abbrev table with optional PROPS."
  (unless (<= (length arguments) 1)
    (signal 'wrong-number-of-arguments (list '(0 . 1) (length arguments))))
  (let ((table (obarray-make))
        (props (car arguments)))
    (abbrev-table-put table :abbrev-table-modiff 0)
    (while (consp props)
      (abbrev-table-put table (pop props) (pop props)))
    table))
(defun abbrev-table-p (&rest arguments)
  "Return non-nil if OBJECT is an abbrev table."
  (unless (= (length arguments) 1)
    (signal 'wrong-number-of-arguments (list '(1 . 1) (length arguments))))
  (let ((object (car arguments)))
    (and (obarrayp object)
         (numberp (abbrev-table-get object :abbrev-table-modiff)))))

(defun abbrev-symbol (&rest arguments)
  "Return the symbol for ABBREV in abbrev TABLE, if defined."
  (unless (<= 1 (length arguments) 2)
    (signal 'wrong-number-of-arguments (list '(1 . 2) (length arguments))))
  (let* ((abbrev (car arguments))
         (table (if (cadr arguments) (cadr arguments)
                  (and (fboundp 'current-buffer-abbrev-table)
                       (current-buffer-abbrev-table))))
         (case-fixed (and table (abbrev-table-get table :case-fixed)))
         (symbol (and table
                      (or (intern-soft abbrev table)
                          (and (not case-fixed)
                               (intern-soft (downcase abbrev) table))))))
    (and symbol (boundp symbol) (symbol-value symbol) symbol)))
(defun abbrev-expansion (&rest arguments)
  "Return the expansion of ABBREV in an abbrev TABLE."
  (unless (<= 1 (length arguments) 2)
    (signal 'wrong-number-of-arguments (list '(1 . 2) (length arguments))))
  (let ((symbol (apply #'abbrev-symbol arguments)))
    (and symbol (symbol-value symbol))))

(defun define-abbrev (&rest arguments)
  "Define ABBREV in TABLE with EXPANSION and optional properties."
  (when (< (length arguments) 3)
    (signal 'wrong-number-of-arguments
            (list '(3 . 4) (length arguments))))
  (let* ((table (nth 0 arguments))
         (abbrev (nth 1 arguments))
         (expansion (nth 2 arguments))
         (hook (nth 3 arguments))
         (props (nthcdr 4 arguments))
         (symbol (intern abbrev table)))
    (set symbol expansion)
    (fset symbol hook)
    (while (consp props)
      (put symbol (pop props) (pop props)))
    (abbrev-table-put table :abbrev-table-modiff
                      (1+ (abbrev-table-get table :abbrev-table-modiff)))
    abbrev))
(defun abbrev-get (&rest arguments)
  "Return PROP from abbreviation symbol ABBREV."
  (unless (= (length arguments) 2)
    (signal 'wrong-number-of-arguments (list 'abbrev-get (length arguments))))
  (get (car arguments) (cadr arguments)))
(defun abbrev-put (&rest arguments)
  "Set PROP to VALUE on abbreviation symbol ABBREV."
  (unless (= (length arguments) 3)
    (signal 'wrong-number-of-arguments (list 'abbrev-put (length arguments))))
  (put (car arguments) (cadr arguments) (nth 2 arguments)))

(defvar nelisp-stdlib-misc--add-hook-implementation (symbol-function 'add-hook))
(defvar nelisp-stdlib-misc--remove-hook-implementation (symbol-function 'remove-hook))
(defun add-hook (&rest arguments)
  "Add to the value of HOOK the function FUNCTION."
  (unless (<= 2 (length arguments) 4)
    (signal 'wrong-number-of-arguments
            (list '(2 . 4) (length arguments))))
  (apply nelisp-stdlib-misc--add-hook-implementation arguments))
(defun remove-hook (&rest arguments)
  "Remove from the value of HOOK the function FUNCTION."
  (unless (<= 2 (length arguments) 3)
    (signal 'wrong-number-of-arguments
            (list '(2 . 3) (length arguments))))
  (apply nelisp-stdlib-misc--remove-hook-implementation arguments))

(defvar nelisp-stdlib-misc--provided-mode-derived-implementation
  (symbol-function 'provided-mode-derived-p))
(defun provided-mode-derived-p (&rest arguments)
  "Non-nil if MODE is derived from a member of MODES."
  (unless arguments
    (signal 'wrong-number-of-arguments (list '(1 . 2) 0)))
  (apply nelisp-stdlib-misc--provided-mode-derived-implementation arguments))

(defun clear-abbrev-table (&rest arguments)
  "Undefine all abbreviations in TABLE, leaving it empty."
  (unless (= (length arguments) 1)
    (signal 'wrong-number-of-arguments (list '(1 . 1) (length arguments))))
  (let* ((table (car arguments))
         (symbol (intern-soft "" table))
         (properties (and symbol (symbol-plist symbol)))
         (modiff (abbrev-table-get table :abbrev-table-modiff)))
    (setq abbrevs-changed t)
    (obarray-clear table)
    (let ((new-symbol (intern "" table)))
      (set new-symbol nil)
      (setplist new-symbol properties))
    (abbrev-table-put table :abbrev-table-modiff (1+ modiff))
    nil))
(defun copy-abbrev-table (&rest arguments)
  "Make a new abbrev table with the same abbreviations as TABLE."
  (unless (= (length arguments) 1)
    (signal 'wrong-number-of-arguments (list '(1 . 1) (length arguments))))
  (let ((table (car arguments))
        (copy (make-abbrev-table)))
    (mapatoms (lambda (symbol)
                (unless (string= (symbol-name symbol) "")
                  (define-abbrev copy (symbol-name symbol)
                    (symbol-value symbol) (symbol-function symbol))))
              table)
    copy))

(defun define-abbrev-table (&rest arguments)
  "Define TABLENAME as an abbrev table initialized by DEFINITIONS."
  (unless (>= (length arguments) 2)
    (signal 'wrong-number-of-arguments (list '(2 . 3) (length arguments))))
  (let* ((tablename (car arguments))
         (definitions (cadr arguments))
         (props (nthcdr 3 arguments))
         (table (and (boundp tablename) (symbol-value tablename))))
    (unless table
      (setq table (make-abbrev-table))
      (set tablename table)
      (unless (boundp 'abbrev-table-name-list)
        (setq abbrev-table-name-list nil))
      (unless (memq tablename abbrev-table-name-list)
        (setq abbrev-table-name-list (cons tablename abbrev-table-name-list))))
    (while (consp props)
      (unless (cdr props)
        (error "Missing value for property %S" (car props)))
      (abbrev-table-put table (pop props) (pop props)))
    (dolist (definition definitions)
      (apply #'define-abbrev table definition))
    nil))

(defvar nelisp-stdlib-misc--substitute-command-keys-implementation
  (symbol-function 'substitute-command-keys))
(fmakunbound 'substitute-command-keys)
(defun substitute-command-keys (&rest arguments)
  "Substitute key references in STRING."
  (unless (<= 1 (length arguments) 3)
    (signal 'wrong-number-of-arguments
            (list '(1 . 3) (length arguments))))
  (apply nelisp-stdlib-misc--substitute-command-keys-implementation arguments))

(defun abbrev--write (sym)
  "Write an abbrev in a readable form to `standard-output'."
  (insert "    (")
  (prin1 (symbol-name sym))
  (insert " ")
  (prin1 (symbol-value sym))
  (insert " ")
  (prin1 (symbol-function sym))
  (insert " :count ")
  (prin1 (abbrev-get sym :count))
  (when (abbrev-get sym :case-fixed)
    (insert " :case-fixed ")
    (prin1 (abbrev-get sym :case-fixed)))
  (when (abbrev-get sym :enable-function)
    (insert " :enable-function ")
    (prin1 (abbrev-get sym :enable-function)))
  (insert ")\n"))

(defun abbrev--describe (sym)
  "Insert a human-readable description of abbrev SYM."
  (when (symbol-value sym)
    (prin1 (symbol-name sym))
    (if (null (abbrev-get sym :system))
        (indent-to 15 1)
      (insert " (sys)")
      (indent-to 20 1))
    (prin1 (abbrev-get sym :count))
    (indent-to 20 1)
    (prin1 (symbol-value sym))
    (when (symbol-function sym)
      (indent-to 45 1)
      (prin1 (symbol-function sym)))
    (terpri)))

(defun abbrev--table-symbols (name &optional system)
  "Return user abbrev symbols from the table named NAME."
  (let ((table (symbol-value name)) (symbols nil))
    (mapatoms (lambda (sym)
                (when (and (symbol-value sym)
                           (or system (not (abbrev-get sym :system))))
                  (push sym symbols)))
              table)
    symbols))

(defun insert-abbrev-table-description (name &optional readable)
  "Insert a full description of abbrev table named NAME before point."
  (let ((symbols (sort (abbrev--table-symbols name readable) #'string-lessp)))
    (let ((standard-output (current-buffer)))
      (if readable
          (progn
            (insert "(")
            (prin1 name)
            (insert ")\n\n")
            (mapc #'abbrev--describe symbols)
            (insert "\n\n"))
        (insert "(define-abbrev-table '")
        (prin1 name)
        (if (null symbols)
            (insert " '())\n\n")
          (insert "\n  '(\n")
          (mapc #'abbrev--write symbols)
          (insert "   ))\n\n")))
      nil)))

(defun nelisp-stdlib-format-seconds (string seconds)
  "Use format control STRING to format the number SECONDS.
The valid format specifiers are:
%y is the number of (365-day) years.
%d is the number of days.
%h is the number of hours.
%m is the number of minutes.
%s is the number of seconds.
%z is a non-printing control flag (see below).
%% is a literal \"%\".

Upper-case specifiers are followed by the unit-name (e.g. \"years\").
Lower-case specifiers return only the unit.

\"%\" may be followed by a number specifying a width, with an
optional leading \".\" for zero-padding.  For example, \"%.3Y\" will
return something of the form \"001 year\".

The \"%s\" spec takes an additional optional parameter,
introduced by the \",\" character, to say how many decimals to
use.  \"%,1s\" means \"use one decimal\".

The \"%z\" specifier does not print anything.  When it is used, specifiers
must be given in order of decreasing size.  To the left of \"%z\", nothing
is output until the first non-zero unit is encountered.

The \"%x\" specifier does not print anything.  When it is used,
specifiers must be given in order of decreasing size.  To the
right of \"%x\", trailing zero units are not output."
  (let ((start 0)
        (units '(("y" "year"   31536000)
                 ("d" "day"       86400)
                 ("h" "hour"       3600)
                 ("m" "minute"       60)
                 ("s" "second"        1)
                 ("z")
                 ("x")))
        (case-fold-search t)
        spec match usedunits zeroflag larger prev name unit num
	leading-zeropos trailing-zeropos fraction minus
        chop-leading chop-trailing)
    (while (string-match "%\\.?[0-9]*\\(,[0-9]\\)?\\(.\\)" string start)
      (setq start (match-end 0)
            spec (match-string 2 string))
      (unless (string-equal spec "%")
        (or (setq match (assoc (downcase spec) units))
            (error "Bad format specifier: `%s'" spec))
        (if (assoc (downcase spec) usedunits)
            (error "Multiple instances of specifier: `%s'" spec))
        (if (or (string-equal (car match) "z")
                (string-equal (car match) "x"))
            (setq zeroflag t)
          (unless larger
            (setq unit (nth 2 match)
                  larger (and prev (> unit prev))
                  prev unit)))
        (push match usedunits)))
    (when (and zeroflag larger)
      (error "Units are not in decreasing order of size"))
    (unless (numberp seconds)
      (setq seconds (float-time seconds)))
    (setq minus (when (< seconds 0) "-") ; Treat -0.0 like 0.0.
	  seconds (abs seconds)
	  seconds (let ((s (floor seconds)))
		    (setq fraction (- seconds s))
		    s))
    (dolist (u units)
      (setq spec (car u)
            name (cadr u)
            unit (nth 2 u))
      (when (string-match
             (format "%%\\(\\.?[0-9]+\\)?\\(,[0-9]+\\)?\\(%s\\)" spec)
             string)
        (cond
         ((string-equal spec "z")
          (setq chop-leading
                (if leading-zeropos
                    (min leading-zeropos (match-beginning 0))
                  ;; The entire spec is zero, get past "%z" to last 0.
                  (+ 2 (match-beginning 0)))))
         ((string-equal spec "x")
          (setq chop-trailing t))
         (t
          ;; Cf article-make-date-line in gnus-art.
          (setq num (floor seconds unit)
                seconds (- seconds (* num unit)))
          (let ((is-zero (zerop (if (= unit 1)
                                    (+ num fraction)
                                  num))))
            ;; Start position of the first non-zero unit.
            (when (and (not leading-zeropos)
                       (not is-zero))
              (setq leading-zeropos (match-beginning 0)))
            (unless is-zero
              (setq trailing-zeropos nil))
            (when (and (not trailing-zeropos)
                       is-zero)
              (setq trailing-zeropos (match-beginning 0))))
          (setq string
                (replace-match
                 (format (if (match-string 2 string)
                             (concat
                              "%"
                              (and (match-string 1 string)
                                   (if (= (elt (match-string 1 string) 0) ?.)
                                       (concat "0" (substring
                                                    (match-string 1 string) 1))
                                     (match-string 1 string)))
                              (concat "." (substring
                                           (match-string 2 string) 1))
                              "f%s")
                           (concat "%" (match-string 1 string) "d%s"))
                         (if (= unit 1)
                             (+ num fraction)
                           num)
                         (if (string-equal (match-string 3 string) spec)
                             ""         ; lower-case, no unit-name
                           (format " %s%s" name
                                   (if (= num 1) "" "s"))))
                 t t string))))))
    (let ((pre string))
      (when (and chop-trailing trailing-zeropos)
        (setq string (substring string 0 trailing-zeropos)))
      (when chop-leading
        (setq string (substring string chop-leading)))
      ;; If we ended up removing everything, return the formatted
      ;; string in full.
      (when (equal string "")
        (setq string pre)))
    (setq string (replace-regexp-in-string "%[zx]" "" string))
    (concat minus (string-trim (string-replace "%%" "%" string)))))

(defun format-seconds (&rest arguments)
  "Format a number of SECONDS according to format control STRING."
  (unless (= (length arguments) 2)
    (signal 'wrong-number-of-arguments (list '(2 . 2) (length arguments))))
  (nelisp-stdlib-format-seconds (car arguments) (cadr arguments)))

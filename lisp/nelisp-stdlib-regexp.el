;;; nelisp-stdlib-regexp.el --- pure-elisp Emacs-regexp matcher  -*- lexical-binding: t; -*-

;; Parser/backtracker state stays dynamically bound through declared specials.
;; Lexical locals admit the same Lisp bodies to the general native compiler.
;; Continuations are explicit and captures use :savestart/:saveend nodes.
;; The nlre- names support host differential tests; standalone installs aliases.

(declare-function nelisp--rx-exec "ext:nelisp-runtime")
(declare-function nelisp-casetab--get-extra-slot "nelisp-stdlib-casetab" (table slot))

(declare-function nelisp--string-search-chars "ext:nelisp-runtime")
(declare-function nelisp--search-forward-literal "ext:nelisp-runtime" (string bound noerror))

(declare-function nelisp--string-search "ext:nelisp-runtime")

(declare-function nelisp--gb-find-char "ext:nelisp-runtime" (buffer char start limit direction))

(declare-function nelisp--closure-cons "ext:nelisp-runtime")

(declare-function nelisp--function-epoch "ext:nelisp-runtime")
(declare-function nelisp--string-content-epoch "ext:nelisp-runtime" ())

(declare-function nelisp-buffer-blen "ext:nelisp-runtime")

(declare-function nelisp-buffer-len "ext:nelisp-runtime")

(declare-function nelisp-buffer-narrow-end "ext:nelisp-runtime")

(declare-function nelisp-buffer-narrow-start "ext:nelisp-runtime")

(declare-function nelisp-buffer-string "ext:nelisp-runtime")

(declare-function nelisp-buffer-tcache "ext:nelisp-runtime")

(declare-function nelisp-buffer-tick "ext:nelisp-runtime")

;; This file implements these obsolete names for the runtime, so its own
;; uses are intentional.  Compile time only.
(eval-when-compile
  (when (boundp 'byte-compile-global-not-obsolete-vars)
    (push 'inhibit-changing-match-data byte-compile-global-not-obsolete-vars)
    (push 'string-as-unibyte byte-compile-not-obsolete-funcs)))

;; `nelisp--tp-do-span' is a prelude macro.  No file requires the prelude,
;; so take its definition from there when compiling this file alone.
(eval-when-compile
  (when (and (boundp 'byte-compile-current-file)
             byte-compile-current-file
             (not (fboundp 'nelisp--tp-do-span)))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                         (file-name-directory byte-compile-current-file)))
      (search-forward "\n(defmacro nelisp--tp-do-span ")
      (goto-char (match-beginning 0))
      (eval (read (current-buffer)) t))))

;; Owned by scripts/nelisp-stdlib-prelude.el.
(defvar nelisp--synmemo-table)
;; Owned by scripts/nelisp-stdlib-prelude.el.
(defvar nelisp--syntax-exposed-buffers)
;; Owned by nelisp-stdlib-misc.el.
(defvar nelisp--tp-string-properties)
;; Owned by nelisp-stdlib-casetab.el.
(defvar nelisp-casetab--builtin-canon)
;; Owned by nelisp-stdlib-casetab.el.
(defvar nelisp-casetab--native-map)
;; Owned by nelisp-stdlib-unicode.el.
(defvar nelisp--unicode-canonical-ranges)
;; Owned by nelisp-stdlib-unicode.el.
(defvar nelisp--unicode-category-ranges)
;; Owned by nelisp-stdlib-unicode.el.
(defvar nelisp--unicode-simple-downcase-ranges)
;; Owned by nelisp-stdlib-unicode.el.
(defvar nelisp--unicode-simple-upcase-ranges)
;; Owned by nelisp-stdlib-unicode.el.
(defvar nelisp--unicode-syntax-ranges)
;; Owned by emacs-word-boundary-data.el.
(defvar emacs-word-boundary-data-codes)
;; Defined further down in this file.
(defvar nlre--builtin-equal-cache)
(defvar nlre--ct-epoch-native)
(defvar nlre--nat-caps)
(defvar nlre--nat-layout)
(defvar nlre--nat-narrow-lines)
(defvar nlre--point-function)
(defvar nlre--window-first)
(defvar nlre--window-growth)
(declare-function nelisp-unicode-canonical-range-bounds "nelisp-stdlib-unicode" (ranges))
(declare-function nelisp--char-table-epoch "ext:nelisp-runtime" ())
(declare-function nelisp--syntax-keys-owner "scripts/nelisp-stdlib-prelude.el" (buffer))
(declare-function nelisp--syntax-keys-ranges "scripts/nelisp-stdlib-prelude.el" (&optional now))
(declare-function nelisp--syntax-propertize-step "scripts/nelisp-stdlib-prelude.el" (pos))
(declare-function nelisp-buffer-overlays "nelisp-buffer" (buffer))
(declare-function nelisp--gb-substring "ext:nelisp-runtime" (b s e))
(declare-function nelisp--looking-at-reference "ext:nelisp-runtime" (regexp &optional inhibit-modify))

(defvar nelisp-casetab--epoch)
(defvar nelisp-casetab--installed-canon)
(defvar nelisp-casetab--current)

(defvar nelisp-casetab--epoch-owner)

(defvar nelisp-casetab--native-extra)

(defvar nelisp-casetab--native-range)

(defvar nelisp--current-buffer)
;; With values: a declaration without one joins the lexical environment of
;; every closure made later, and each call that prepares one walks that list.
(defvar syntax-propertize-function nil)
;; Bound from the start, so the scans test it without a `boundp' call.
(defvar syntax-propertize--done -1)
(defvar parse-sexp-lookup-properties nil)
(defvar nlre--syntax-trying nil
  "Non-nil while a match runs under a syntax propertization wrapper.")
(defvar char-property-alias-alist nil)

(defvar nlre--last-buffer)

(defvar nlre--last-caps)

(defvar inhibit-changing-match-data)

(defvar parse-sexp-lookup-properties)

(defvar nlre--gcount 0 "Group counter during a parse.")

(defvar nlre--fold nil "Non-nil while the current match folds case.")

(defvar nlre--inhibit-search-fastmap nil "Non-nil for direct looking-at matches.")

(defvar default-text-properties nil
  "Default text properties; also bound during the standalone bootstrap.")

(defvar search-spaces-regexp)

(declare-function nelisp--split-on-char "nelisp-stdlib-regexp" (string char omit-empty))

(declare-function emacs-char-table-ref "emacs-char-table" (table character))

(defvar nlre--compiled-cache (make-hash-table :test 'equal)
  "Pattern-keyed buckets of compiled regexp cache entries.")

(defvar nlre--compiled-cache-count 0
  "Number of entries currently tracked in `nlre--compiled-cache'.")

(defvar nlre--compiled-cache-limit 1024
  "Maximum compiled regexp patterns retained by the LRU cache.
Doc T48d: a real init.el's `with-eval-after-load' feature-name checks
alone produce hundreds of distinct load-history-shaped patterns; at the
old limit of 32 essentially every one of them was a cache miss on every
pass, so raising this is what turns repeat passes over a wide corpus of
distinct patterns from all-cold into (after the first pass) all-warm.")

(defvar nlre--compiled-cache-tail nil
  "Least recently used compiled entry.")

(defvar nlre--match-end-limit nil
  "Dynamic exclusive ceiling for characters consumed by the matcher.
The full input length remains available for anchors and boundary context.")

(defvar nlre--compiled-cache-last nil
  "The most recently added-or-hit entry: an O(1) repeat-call shortcut for
`nlre--compiled-pattern', and the head of the recency list.")

(defvar nlre--syntax-table-reader
  (cond ((fboundp 'current-syntax-table) 'current-syntax-table)
        ((fboundp 'syntax-table) 'syntax-table)))

(defvar nlre--case-table-reader
  (and (fboundp 'current-case-table) 'current-case-table))

(defvar nlre--syntax-table nil
  "Syntax table of the match in progress, read once per match.
GNU sets up gl_state's syntax table once per search
\(`RE_SETUP_SYNTAX_TABLE_FOR_OBJECT', regex-emacs.c:3462) and each
`syntaxspec' then reads `SYNTAX (c)' from it (regex-emacs.c:5195).
`nlre-string-match' resets this to nil (the other entries bind it); the
first syntax test stores the
table, t when the provider's table is not a char-table (its `char-syntax'
answers instead), or `none' before any `char-syntax' exists.")

(defconst nlre--syntax-designators " .w_()'\"$\\/<>@!|"
  "GNU syntax.c:1084 `syntax_code_spec': the designator of each class code.")

(defvar nlre--translate-table nil
  "Canonical case translation descriptor bound during compilation
and matching.  Nil selects the portable downcase fallback.")

(defvar nlre--compiled-class-table nil
  "Case translation snapshot retained by a cached compiled regexp.")

(defvar nlre--saw-posix-case-class nil
  "Non-nil during compilation when a POSIX upper/lower class is parsed.")
(defvar nlre--compiled-category-table nil
  "Category table snapshot retained by a cached category regexp.")
(defvar nlre--saw-category-class nil
  "Non-nil during compilation when a category escape is parsed.")

(defvar nlre--syntax-cache-generation 0
  "Global generation of syntax-dependent compiled regexp entries.")

(defvar nlre--syntax-cache-wrapper nil
  "Function cell installed for syntax-cache invalidation.")

(defvar nlre--syntax-cache-original-function nil
  "Underlying mutator last captured by the syntax-cache wrapper.")

(defvar nlre--syntax-cache-installing nil)

(defvar nlre--translate-cache (make-hash-table :test 'eq :weakness 'key)
  "Case table identity -> [canon, lookup, ASCII page, ASCII-fold, public lookup,
native table, unibyte-fold, standard].  ASCII-fold is non-nil when the canon
maps 0..127 as the built-in fold does, unibyte-fold when it translates a unibyte
target as the built-in fold does (`nlre--unibyte-fold-agrees-p'); both feed
`nlre--search-translate-table'.  The native
table slot is the canon itself when the runtime owns it:
`nlre--fold-char' then translates a character as GNU's `char_table_translate'
does (character.h:592), with one table read.
Selected nonstandard tables read their canon live. The standard table
uses the built-in fold when its canonical mapping agrees.")

(defvar nlre--case-owner-cache (make-hash-table :test 'eq :weakness 'key)
  "Case-table identity -> extra accessor, under `nlre--case-public-extra'.")

(defvar nlre--case-public-extra nil)

(defvar nlre--current-buffer-function #'current-buffer
  "`current-buffer', called through this variable in the hot entries.
Its inline opcode (112) is not in the VM allowlist and one such opcode
demotes a whole function to the interpreter; `funcall' of the literal function
is folded back into that opcode by the byte optimizer.")

(defvar nlre--translate-memo-buffer nil
  "Buffer whose case-fold translation `nlre--translate-memo' holds.")

(defvar nlre--translate-memo-epoch nil
  "`nelisp-casetab--epoch' when `nlre--translate-memo' was read.")

(defvar nlre--translate-memo-function-epoch nil
  "Function-cell epoch when the case-table setter was checked.")

(defvar nlre--have-function-epoch (fboundp 'nelisp--function-epoch))

(defvar nlre--translate-memo nil
  "The memoized result of `nlre--read-translate-table'.")

(defvar nlre--compiled-cache-hits 0
  "Number of compiled regexp cache hits.")

(defvar nlre--compiled-cache-misses 0
  "Number of compiled regexp cache misses.")

(defvar nlre--string-match-calls 0
  "Number of calls to `nlre-string-match'.")

(defvar nlre--leading-filter-calls 0
  "Number of `nlre-string-match' calls that selected the leading filter.")

(defvar nlre--string-match-counter-file nil
  "When non-nil, file path receiving periodic `nlre-string-match' call counts.")

(defvar nlre--string-match-counter-interval 1000
  "Call interval for `nlre--string-match-counter-file' updates.")

(defvar nlre--parse-tree-last nil
  "Private input, string kind, spaces, expanded pattern, AST and group count.")

(defun nlre--compiled-cache-clear ()
  "Clear the compiled regexp cache and its entry count."
  ;; `clrhash' costs about 100ms even when this runtime's table is empty.
  (setq nlre--compiled-cache (make-hash-table :test 'equal)
        nlre--translate-cache (make-hash-table :test 'eq :weakness 'key)
        nlre--builtin-equal-cache (make-hash-table :test 'eq :weakness 'key)
        nlre--case-owner-cache (make-hash-table :test 'eq :weakness 'key)
        nlre--translate-memo-buffer nil
        nlre--compiled-cache-count 0
        nlre--compiled-cache-tail nil
        nlre--compiled-cache-last nil
        nlre--parse-tree-last nil))

(when (and nlre--compiled-cache-last
           (< (length nlre--compiled-cache-last) 11))
  (nlre--compiled-cache-clear))

;; Entry: [PATTERN FOLD/TRANSLATE-KEY SEARCH-SPACES SYNTAX-DEPENDENT
;;         SYNTAX-TABLE COMPILED PREVIOUS MULTIBYTE ORIGINAL-PATTERN GENERATION NEXT].
;; PREVIOUS points toward the most recently used entry.

(defun nlre--pattern-syntax-dependent-p (pat)
  "Non-nil when PAT contains an escape whose meaning uses the syntax table."
  (let ((i 0) (n (length pat)) hit)
    (while (and (not hit) (< i n))
      (if (and (eq (aref pat i) ?\\) (< (1+ i) n))
          (let ((c (aref pat (1+ i))))
            (when (memq c '(?s ?S ?w ?W ?b ?B ?< ?> ?_)) (setq hit t))
            (setq i (+ i 2)))
        (setq i (1+ i))))
    hit))

;;;###autoload

(defun nlre-clear-syntax-cache ()
  "Invalidate all syntax-dependent compiled regexps; return nil.
Call after successful `modify-syntax-entry', including changes to a parent
or unrelated table: inheritance can affect other cached tables.  Repeated
calls are harmless, and non-syntax entries remain usable.  Like GNU Emacs,
direct `aset' on a syntax table does not clear this cache; callers making
such changes must invalidate explicitly.  Hits compare table identity and
this global generation without walking the table."
  (setq nlre--syntax-cache-generation (1+ nlre--syntax-cache-generation))
  nil)

(defun nlre--install-syntax-cache-hook ()
  "Connect public syntax-table mutation before caching a compiled regexp.
Also forgets the per-call syntax maps when a char-table was written since they
were filled (`nlre--ct-epoch-sync'); every filler and the harvested
`nlre--nat-syn-ensure' call this first.
The library may also call `nlre-clear-syntax-cache' directly from its mutator.
Observe function-cell replacement in constant time: this bootstrap's raw
defalias does not preserve advice when a later library supplies its mutator.
Capture that callable directly instead of autoloading the nadvice substrate."
  (nlre--ct-epoch-sync)
  (unless (or nlre--syntax-cache-installing
              (and nlre--syntax-cache-wrapper
                   (eq nlre--syntax-cache-wrapper
                       (symbol-function 'modify-syntax-entry))))
    (when (fboundp 'modify-syntax-entry)
      (let ((nlre--syntax-cache-installing t)
            (original (symbol-function 'modify-syntax-entry)))
        ;; Retain the provider's documentation and its argument/error checks.
        ;; ORIGINAL is a lexical capture: a later installation cannot change
        ;; the callable used by an already retained wrapper.
        (when (fboundp 'documentation)
          (put 'modify-syntax-entry 'function-documentation (documentation original t)))
        (fset 'modify-syntax-entry
              (lambda (&rest args)
                (prog1 (apply original args) (nlre-clear-syntax-cache))))
        (setq nlre--syntax-cache-original-function original
              nlre--syntax-cache-wrapper (symbol-function 'modify-syntax-entry))
        ;; A replacement could have mutated tables before this next lookup.
        (nlre-clear-syntax-cache)))))

(defun nlre--native-case-table-p (table)
  "Whether TABLE is owned by the native runtime, independent of adapters."
  (and (boundp 'nelisp-casetab--native-p)
       (funcall nelisp-casetab--native-p table)))

(defvar nlre--builtin-equal-cache (make-hash-table :test 'eq :weakness 'key)
  "Native canon identity -> (EPOCH . VERDICT): whether it maps every
character as `nelisp-casetab--builtin-canon' does, judged at EPOCH.")

(defun nlre--canon-subset-p (a b)
  "Non-nil when native canon B maps each character A maps as A does."
  (let ((ok t) (lookup nelisp-casetab--native-range))
    (funcall nelisp-casetab--native-map
             (lambda (range _value)
               (when ok
                 (let ((from (if (consp range) (car range) range))
                       (to (if (consp range) (cdr range) range)))
                   (while (and ok (<= from to))
                     (unless (eql (or (funcall lookup a from) from)
                                  (or (funcall lookup b from) from))
                       (setq ok nil))
                     (setq from (1+ from))))))
             a)
    ok))

(defun nlre--canon-builtin-equal-p (canon)
  "Non-nil when native CANON maps every character as the built-in canon.
GNU set_case_table rebuilds the canon whenever a case table changes
\(e.g. `set-case-syntax-pair' in characters.el), so the standard table's
canon is a new object even when its mapping is the pristine one; searches
through such a canon can use the built-in fold.  The verdict holds for one
`nelisp-casetab--epoch': every case-table install or extra-slot write
re-judges it.  As for the ASCII summary in `nlre--read-translate-table',
a direct in-place edit of a native canon is not observable here."
  (let ((builtin nelisp-casetab--builtin-canon)
        (epoch (and (boundp 'nelisp-casetab--epoch) nelisp-casetab--epoch)))
    (and builtin
         (nlre--native-case-table-p canon)
         (nlre--native-case-table-p builtin)
         (let ((cached (gethash canon nlre--builtin-equal-cache)))
           (if (and cached (eql (car cached) epoch))
               (cdr cached)
             (let ((verdict (and (nlre--canon-subset-p canon builtin)
                                 (nlre--canon-subset-p builtin canon)
                                 t)))
               (puthash canon (cons epoch verdict) nlre--builtin-equal-cache)
               verdict))))))

(defun nlre--translate-owner-p ()
  "Whether the current setter still uses the epoch-aware implementation."
  (when (boundp 'nelisp-casetab--epoch-owner)
    (let* ((owner nelisp-casetab--epoch-owner)
           (current (symbol-function 'set-case-table)))
      (and current
           (or (eq current owner)
               ;; Native publication can replace the function object with
               ;; a wrapper around the same closure.  Compare its identity,
               ;; including the environment, rather than its source text.
               (and (fboundp 'nelisp--closure-cons)
                    (let ((closure (nelisp--closure-cons owner)))
                      (and closure (eq closure (nelisp--closure-cons current))))))))))

(defun nlre--current-translate-table ()
  "The case-fold translation of the current buffer's canon.
GNU's searches read the buffer's case_canon_table slot (search.c:405-410),
which only `set-case-table' and `set-standard-case-table' change.  Memoize
the read per buffer and `nelisp-casetab--epoch', which the case-table code
bumps on every such change and on every extra-slot write.  The memo is used
only while the epoch-aware `set-case-table' is installed."
  (let ((buffer (if nlre--have-function-epoch nelisp--current-buffer
                  (funcall nlre--current-buffer-function)))
        (function-epoch (and nlre--have-function-epoch (nelisp--function-epoch))))
    (if (and (eq buffer nlre--translate-memo-buffer)
             (eq nelisp-casetab--epoch nlre--translate-memo-epoch)
             function-epoch
             (eq function-epoch nlre--translate-memo-function-epoch))
        nlre--translate-memo
      (nlre--refresh-translate-memo buffer function-epoch))))

(defun nlre--refresh-translate-memo (buffer function-epoch)
  "Refresh the translation memo for BUFFER and FUNCTION-EPOCH."
  (let* ((owner (nlre--translate-owner-p))
         (value (if (and owner (eq buffer nlre--translate-memo-buffer)
                         (eq nelisp-casetab--epoch nlre--translate-memo-epoch))
                    nlre--translate-memo
                  (nlre--read-translate-table))))
    ;; Preparing an invalidated table can change the case epoch.
    (setq nlre--translate-memo-buffer (and owner buffer))
    (when owner
      (setq nlre--translate-memo-epoch nelisp-casetab--epoch
            nlre--translate-memo-function-epoch function-epoch
            nlre--translate-memo value))
    value))

(defun nlre--read-translate-table ()
  "Read the current canon once, retaining its live owner-specific lookup.
Nil when that canon is the pristine standard one,
`nelisp-casetab--builtin-canon': its mapping is the matcher's built-in fold
for every Unicode scalar (all 1,114,112 checked on batch D''' with the
canon scan of syntax-rt's tools/ai/syntax-rt-canon-scan.el), so the search
needs no table.  GNU likewise trusts a translate table's identity
\(search.c:220)."
  (let* ((reader (or nlre--case-table-reader
                     (and (fboundp 'current-case-table)
                          (setq nlre--case-table-reader 'current-case-table))))
         (case-table (and reader (funcall reader)))
         (public-extra (symbol-function 'char-table-extra-slot))
         ;; Installing a different public owner invalidates its accessor
         ;; selection.  Type dispatch is needed only on a new table.
         (owner (when (eq public-extra nlre--case-public-extra)
                  (and case-table (gethash case-table nlre--case-owner-cache))))
         (extra
          (if owner owner
            (when case-table
              (unless (eq public-extra nlre--case-public-extra)
                (setq nlre--case-public-extra public-extra
                      nlre--case-owner-cache (make-hash-table :test 'eq :weakness 'key)))
              (let ((accessor (if (char-table-p case-table) public-extra
                                (and (nlre--native-case-table-p case-table)
                                     nelisp-casetab--native-extra))))
                (puthash case-table accessor nlre--case-owner-cache)
                accessor))))
         ;; GNU search.c reads the buffer canon once.  NeLisp stores it in
         ;; extra slot 1; prepare an invalidated case table before reading it.
         (canon (or (and (boundp 'nelisp-casetab--current)
                     (eq case-table nelisp-casetab--current)
                     (boundp 'nelisp-casetab--installed-canon)
                     nelisp-casetab--installed-canon)
                  (when extra
                    (or (funcall extra case-table 1)
                        (progn (set-case-table case-table)
                               (funcall extra case-table 1))))))
         (standard (and canon (fboundp 'standard-case-table)
                        (eq case-table (standard-case-table)))))
    (unless (and standard (boundp 'nelisp-casetab--builtin-canon)
                 (or (eq canon nelisp-casetab--builtin-canon)
                     (nlre--canon-builtin-equal-p canon)))
      (let* ((public-lookup (symbol-function 'char-table-range))
             (cached (and canon (gethash case-table nlre--translate-cache))))
        (if (and cached (eq canon (aref cached 0))
                 (eq public-lookup (aref cached 4))
                 (eq standard (aref cached 7)))
            cached
          (let ((lookup (and canon
                             (if (char-table-p canon) public-lookup
                               (and (nlre--native-case-table-p canon)
                                    nelisp-casetab--native-range)))))
            (when lookup
              (let* ((native (and (nlre--native-case-table-p canon) canon))
                     (entry (vector canon lookup nil t public-lookup native t standard)))
                ;; A selected case table can expose its canon to Lisp, even
                ;; when it shares the standard table's canon. GNU translates
                ;; the subject through that live object. Only summarize the
                ;; native canon of the standard table.
                (if (not (and native standard))
                    (progn (aset entry 3 nil) (aset entry 6 nil))
                  (let ((ascii (make-vector 256 nil)) (character 0))
                    (while (< character 256)
                      (let ((value (or (funcall lookup canon character) character)))
                        (aset ascii character value)
                        (when (and (< character 128)
                                   (or (not (integerp value))
                                       (/= value (if (and (>= character 65) (<= character 90))
                                                     (+ character 32) character))))
                          (aset entry 3 nil)))
                      (setq character (1+ character)))
                    (unless (nlre--unibyte-fold-agrees-p canon lookup ascii)
                      (aset entry 6 nil))))
                (puthash case-table entry nlre--translate-cache)
                entry))))))))

(defun nlre--unibyte-fold-agrees-p (canon lookup page)
  "Non-nil when CANON translates a unibyte target as the built-in fold does.
LOOKUP reads CANON and PAGE holds its values for the codes 0..255; the
caller checks ASCII (slot 3).  For a unibyte target GNU's matcher
\(regex-emacs.c) translates a byte 128..255 in only two places: anychar
translates the character of that code and compares the result with
newline (RE_STRING_CHAR_AND_LENGTH), and bcmp_translate translates the
byte's raw-byte character (GET_CHAR_AFTER, RE_CHAR_TO_MULTIBYTE); the
exactn and charset arms leave raw bytes alone (CHAR_BYTE8_P).  So only
newline membership matters in 128..255: the library canon keeps MICRO SIGN
181 where GNU and the built-in fold give 956, and neither is newline."
  (let ((code 128) (agree t))
    (while (and agree (< code 256))
      (setq agree (eq (eql (aref page code) 10)
                      (eql (nlre--translate-char code nil) 10))
            code (1+ code)))
    (setq code #x3fff80)
    (while (and agree (<= code #x3fffff))
      (setq agree (eql (or (funcall lookup canon code) code)
                       (nlre--translate-char code nil))
            code (1+ code)))
    agree))

(defun nlre--ascii-search-string-p (text table)
  "Non-nil if matching TEXT translates only characters TABLE folds as built in.
GNU's matcher (regex-emacs.c) translates the target character by character.
A multibyte TEXT qualifies when every character is ASCII: its character and
byte counts are equal exactly then, and both are O(1).  A unibyte TEXT
needs no scan.  Its bytes 128..255 are raw bytes, which the exactn and
charset arms never translate (CHAR_BYTE8_P after RE_CHAR_TO_MULTIBYTE),
but anychar translates a byte as the character of that code and
bcmp_translate translates its raw-byte character, so TABLE must agree with
the built-in fold there (slot 6, `nlre--unibyte-fold-agrees-p')."
  (if (multibyte-string-p text)
      (= (length text) (string-bytes text))
    (aref table 6)))

(defun nlre--ascii-search-regexp-p (regexp)
  "Non-nil if REGEXP translates only ASCII characters when compiled.
regex_compile (regex-emacs.c) passes through TRANSLATE a literal
\(normal_char), each ASCII range member (SETUP_ASCII_RANGE) and each class
member below 0x80; a unibyte pattern's bytes 128..255 are raw bytes that
it stores untranslated (normal_char, SETUP_UNIBYTE_RANGE).  So only a
multibyte pattern with a non-ASCII character can compile differently
under two tables that agree on ASCII."
  (or (not (multibyte-string-p regexp))
      (= (length regexp) (string-bytes regexp))))

(defvar nlre--nat-canon-eqv nil
  "Equivalence table of the case table while compiling a canon program.")

(defvar nlre--nat-canon-backref nil
  "Non-nil when the canon program being compiled has a back reference.")

(defvar nlre--nat-canon-last nil
  "[TRANSLATION REGEXP (PROGRAM . GROUPS) GENERATION SYNTAX-TABLE EPOCH].
The last program prepared for a case table other than the built-in one; the
direct search leaves publish it.")

(defvar nlre--nat-canon-cache (make-hash-table :test 'equal)
  "Regexp -> entry laid out as `nlre--nat-canon-last'.")

(defun nlre--search-translate-table (regexp text)
  "The case translation for searching TEXT with REGEXP, nil for the built-in fold.
GNU compiles and matches through the buffer's canon (search.c:405-410).
When the canon folds ASCII as built in, REGEXP translates only ASCII
\(`nlre--ascii-search-regexp-p') and TEXT presents only characters the
canon folds as built in (`nlre--ascii-search-string-p'), every TRANSLATE
the search performs equals the built-in fold, so the search runs as one
under the built-in fold and keeps the fast plans the table path cannot
use.  This holds for any owner's canon, modified or not."
  ;; Inlined `nlre--ascii-search-string-p' and `nlre--ascii-search-regexp-p'
  ;; (kept above for other callers): a multibyte string is ASCII exactly
  ;; when its character and byte counts agree, which also holds for every
  ;; unibyte string, so the regexp test needs no kind query; a unibyte TEXT
  ;; qualifies only through slot 6.  This is the per-call fold setup of every
  ;; case-folding `string-match', so it avoids two calls and two kind queries.
  (let ((table (nlre--current-translate-table)))
    (when table (nlre--nat-canon-prepare regexp))
    (if (and table (aref table 3) (null search-spaces-regexp)
             (if (aref table 6)
                 (= (length text) (string-bytes text))
               (and (multibyte-string-p text)
                    (= (length text) (string-bytes text))))
             (= (length regexp) (string-bytes regexp)))
        nil
      table)))

(defun nlre--cache-entry-match-p (e pat fold spaces)
  (and (string= pat (aref e 0))
       (eq (multibyte-string-p pat) (aref e 7))
       (eq (and fold (if nlre--translate-table (aref nlre--translate-table 0) t)) (aref e 1))
       (or (eq spaces (aref e 2)) (equal spaces (aref e 2)))
       (or (not (aref e 3))
           (progn
             (nlre--install-syntax-cache-hook)
             (and (= nlre--syntax-cache-generation (aref e 9))
                  (eq (and nlre--syntax-table-reader
                           (funcall nlre--syntax-table-reader))
                      (aref e 4)))))))

(defun nlre--cache-find (pat fold spaces)
  (let ((xs (gethash pat nlre--compiled-cache)) hit)
    (while (and xs (not hit))
      (let ((e (car xs)))
        (if (nlre--cache-entry-match-p e pat fold spaces)
            (setq hit e)
          (setq xs (cdr xs)))))
    hit))

(defun nlre--cache-unlink (entry)
  (let ((previous (aref entry 6)) (next (aref entry 10)))
    (if previous (aset previous 10 next)
      (setq nlre--compiled-cache-last next))
    (if next (aset next 6 previous)
      (setq nlre--compiled-cache-tail previous))))

(defun nlre--cache-push (entry)
  (let ((head nlre--compiled-cache-last))
    (aset entry 6 nil)
    (aset entry 10 head)
    (if head (aset head 6 entry)
      (setq nlre--compiled-cache-tail entry))
    (setq nlre--compiled-cache-last entry)))

(defun nlre--cache-touch (entry)
  (nlre--cache-unlink entry)
  (nlre--cache-push entry))

(defun nlre--cache-evict ()
  (let* ((victim nlre--compiled-cache-tail)
         (pat (aref victim 0))
         (rest (delq victim (gethash pat nlre--compiled-cache))))
    (nlre--cache-unlink victim)
    (aset victim 6 nil)
    (aset victim 10 nil)
    (if rest (puthash pat rest nlre--compiled-cache)
      (remhash pat nlre--compiled-cache))
    (setq nlre--compiled-cache-count (1- nlre--compiled-cache-count))))

(defun nlre--cache-add (pat fold spaces syntax-dependent syntax-table compiled)
  ;; Key on a private copy: a caller may mutate PAT in place afterwards
  ;; (GNU recompiles on content), and a mutated key would both poison the
  ;; hash and make the `eq' head shortcut return a stale program.
  (let* ((original pat)
         (pat (copy-sequence pat))
         (e (vector pat (and fold (if nlre--translate-table (aref nlre--translate-table 0) t))
                   ;; GNU search.c keeps the whitespace object itself.
                   (and (stringp spaces) spaces)
                   syntax-dependent syntax-table compiled
                   nil (multibyte-string-p pat) original
                   nlre--syntax-cache-generation nil)))
    (puthash pat (cons e (gethash pat nlre--compiled-cache))
             nlre--compiled-cache)
    (nlre--cache-push e)
    (setq nlre--compiled-cache-count (1+ nlre--compiled-cache-count))

    (when (> nlre--compiled-cache-count nlre--compiled-cache-limit)
      (nlre--cache-evict))
    compiled))

(defun nlre--check-regexp-size (regexp)
  "Reject oversized plain ASCII literals at GNU's compiled-buffer boundary."
  (when (and (> (length regexp) 32504)
             (nlre--ascii-text-p regexp)
             (nlre--sm-plain-p regexp 0))
    (signal 'invalid-regexp (list "Regular expression too big"))))

(defun nlre--compiled-pattern (pat)
  "Return cached compiled representation for PAT.
The result is [AST GROUP-COUNT FAST-PLAN]."
  (nlre--check-regexp-size pat)
  (let ((entry nlre--compiled-cache-last))
    ;; String kind cannot change in place.  Identity avoids the kind query,
    ;; while the private content snapshot still detects ASET on the caller's
    ;; original string.  Syntax validation is constant-time as well.
    (if (and entry
             (string= pat (aref entry 0))
             (or (eq pat (aref entry 8))
                 (eq (multibyte-string-p pat) (aref entry 7)))
             (eq (and case-fold-search (if nlre--translate-table (aref nlre--translate-table 0) t)) (aref entry 1))
             (or (eq search-spaces-regexp (aref entry 2))
                 (equal search-spaces-regexp (aref entry 2)))
             (or (not (aref entry 3))
                 (progn
                   (nlre--install-syntax-cache-hook)
                   (and (= nlre--syntax-cache-generation (aref entry 9))
                        (eq (and nlre--syntax-table-reader
                                 (funcall nlre--syntax-table-reader))
                            (aref entry 4))))))
        (progn
          (setq nlre--compiled-cache-hits (1+ nlre--compiled-cache-hits))
          (aref entry 5))
      (nlre--compiled-pattern-slow pat))))

(defun nlre--compiled-pattern-slow (pat)
  "Validate syntax-sensitive or older entries, or compile PAT on a miss."
  (let* ((fold (and case-fold-search t))
         (spaces search-spaces-regexp)
         (head nlre--compiled-cache-last)
         ;; Inline the overwhelmingly common most-recent literal entry.  The
         ;; bucket path retains the shared validator for collisions and older
         ;; entries; keeping every content check here is what makes mutation
         ;; of caller-owned PAT/SPACES safe despite this shortcut.
         (entry (if (and head
                         (string= pat (aref head 0))
                         (eq (multibyte-string-p pat) (aref head 7))
                         (eq (and fold (if nlre--translate-table (aref nlre--translate-table 0) t)) (aref head 1))
                         (or (eq spaces (aref head 2))
                             (equal spaces (aref head 2)))
                         (or (not (aref head 3))
                             (progn
                               (nlre--install-syntax-cache-hook)
                               (and (= nlre--syntax-cache-generation (aref head 9))
                                    (eq (and nlre--syntax-table-reader
                                             (funcall nlre--syntax-table-reader))
                                        (aref head 4))))))
                    head
                  (nlre--cache-find pat fold spaces))))
    (if entry
      (progn
          (setq nlre--compiled-cache-hits (1+ nlre--compiled-cache-hits))
          (unless (eq entry head)
            ;; GNU retains compiled class bitmaps for its 20-entry search
            ;; cache. Refresh our class image when this larger AST cache has
            ;; let the pattern fall beyond that same recency window.
            (when (aref (aref entry 5) 10)
              (let ((cursor nlre--compiled-cache-last) (age 0))
                (while (and cursor (not (eq cursor entry)) (< age 20))
                  (setq cursor (aref cursor 10) age (1+ age)))
                (when (and cursor (not (eq cursor entry)))
                  (aset (aref entry 5) 10 (nlre--class-table-snapshot)))))
            (when (aref (aref entry 5) 11)
              (let ((cursor nlre--compiled-cache-last) (age 0))
                (while (and cursor (not (eq cursor entry)) (< age 20))
                  (setq cursor (aref cursor 10) age (1+ age)))
                (when (and cursor (not (eq cursor entry)))
                  (aset (aref entry 5) 11 (copy-category-table (category-table))))))
            (nlre--cache-touch entry))
          (aref entry 5))
      (nlre--install-syntax-cache-hook)
      (setq nlre--compiled-cache-misses (1+ nlre--compiled-cache-misses))
      (let* ((syntax-dependent (and (nlre--pattern-syntax-dependent-p pat) t))
             (syntax-table (and syntax-dependent nlre--syntax-table-reader
                                (funcall nlre--syntax-table-reader)))
             (compiled (nlre--compile-pattern pat fold spaces)))
        (nlre--cache-add pat fold spaces syntax-dependent syntax-table compiled)))))

(defun nlre--parse (pat)
  "Parse PAT into a top-level node (a :seq or :alt). Sets group count."
  (setq nlre--gcount 0)
  (let ((r (nlre--parse-alt pat 0 (length pat))))
    (when (< (cdr r) (length pat))
      (signal 'invalid-regexp (list "Unmatched ) or \\)")))
    (car r)))

(defun nlre--parse-alt (pat i n)
  "Parse alternation from I; return (NODE . newpos).  Stops at \\) or end."
  (let ((branches nil) (cont t) (cur nil))
    (while cont
      (let ((r (nlre--parse-seq pat i n)))
        (setq cur (car r) i (cdr r))
        (setq branches (cons cur branches))
        (if (and (< (1+ i) n) (eq (aref pat i) ?\\) (eq (aref pat (1+ i)) ?|))
            (setq i (+ i 2))
          (setq cont nil))))
    (setq branches (nreverse branches))
    (cons (if (= (length branches) 1) (list :seq (car branches))
            (list :alt branches))
          i)))

(defun nlre--parse-seq (pat i n)
  "Parse a sequence of pieces from I; return (LIST-OF-NODES . newpos).
Stops at \\| , \\) , or end."
  (let ((nodes nil) (cont t))
    (while (and cont (< i n))
      (let ((c (aref pat i)) (next (1+ i)))
        (cond
         ;; end of this seq: \| or \)
         ((and (eq c ?\\) (< next n)
               (let ((d (aref pat next))) (or (eq d ?|) (eq d ?\)))))
          (setq cont nil))
         ;; Ordinary unquantified characters form a literal node directly.
         ((and (not (or (eq c ?.) (eq c ?^) (eq c ?$) (eq c ?\[) (eq c ?\\)))
               (or (= next n) (not (memq (aref pat next) '(?* ?+ ?? ?\\)))))
          (setq nodes (cons (list :lit c) nodes) i next))
         (t
          (let* ((ar (nlre--parse-atom pat i n))
                 (atom (car ar)) (j (cdr ar)))
            ;; Operators, each applied to all before it.
            (let ((q (and (< j n) (aref pat j))) (more t) zero many lazy)
              (while more
                (cond
                 ;; GNU regex-emacs.c: `*', `+' and `?' right after `^' or
                 ;; \\=` are ordinary characters (nothing to repeat).
                 ((and (memq q '(?* ?+ ??))
                       (not (eq (car atom) :bos))
                       (not (and (eq (car atom) :bol) (eq (aref pat (1- j)) ?^))))
                  ;; It collapses a run of them into one operator: any `*' or
                  ;; `?' allows zero, any `*' or `+' many, and a `?' after
                  ;; another operator only makes the loop non-greedy.
                  (setq zero nil many nil lazy nil)
                  (while (memq q '(?* ?+ ??))
                    (if (and (eq q ??) (or zero many)) (setq lazy t)
                      (unless (eq q ?+) (setq zero t))
                      (unless (eq q ??) (setq many t)))
                    (setq j (1+ j) q (and (< j n) (aref pat j))))
                  (setq atom (list (if many
                                       (if zero (if lazy :lazystar :star)
                                         (if lazy :lazyplus :plus))
                                     (if lazy :lazyopt :opt))
                                   atom)))
                 ((and (eq q ?\\) (< (1+ j) n) (eq (aref pat (1+ j)) ?{))
                  (let ((br (nlre--parse-brace atom pat (+ j 2) n)))
                    ;; br = (REVERSED-NODES . newpos)
                    (setq j (cdr br) q (and (< j n) (aref pat j)))
                    (if (or (memq q '(?* ?+ ??))
                            (and (eq q ?\\) (< (1+ j) n) (eq (aref pat (1+ j)) ?{)))
                        (setq atom (list :seq (reverse (car br))))
                      (setq nodes (append (car br) nodes) more nil))))
                 (t (setq nodes (cons atom nodes) more nil)))))
            (setq i j))))))
    ;; These are freshly allocated list cells.  Reverse their spine here,
    ;; reusing the finished loop state, rather than dispatching to the
    ;; generic sequence operation (which also handles strings and vectors).
    (setq cont nil)
    (while nodes
      (setq n (cdr nodes))
      (setcdr nodes cont)
      (setq cont nodes nodes n))
    (cons cont i)))

(defun nlre--parse-interval-count (pat k n default)
  "Read an interval count at K, or use DEFAULT when there are no digits.
Return (COUNT . POSITION) with POSITION at the next non-digit."
  (let ((count nil))
    (while (and (< k n) (<= ?0 (aref pat k) ?9))
      (setq count (+ (* (or count 0) 10) (- (aref pat k) ?0))
            k (1+ k))
      (when (> count #xffff)
        (signal 'invalid-regexp '("Invalid content of \\{\\}"))))
    (when (= k n)
      (signal 'invalid-regexp '("Unmatched \\{")))
    (cons (or count default) k)))

(defun nlre--parse-brace (atom pat k n)
  "Parse an interval in PAT starting at K (after \\{).
Return (REVERSED-EXPANSION-NODES . NEWPOS).  With no ATOM, validate
the interval and parse the opening brace as a literal."
  (let* ((start k)
         (lower (nlre--parse-interval-count pat k n 0))
         (minv (car lower))
         (upper (if (eq (aref pat (cdr lower)) ?,)
                    (nlre--parse-interval-count pat (1+ (cdr lower)) n nil)
                  lower))
         (maxv (car upper))
         (close (cdr upper)))
    (unless (and (or (null maxv) (<= minv maxv))
                 (eq (aref pat close) ?\\))
      (signal 'invalid-regexp '("Invalid content of \\{\\}")))
    (when (= (1+ close) n)
      (signal 'invalid-regexp '("Trailing backslash")))
    (unless (eq (aref pat (1+ close)) ?})
      (signal 'invalid-regexp '("Invalid content of \\{\\}")))
    (setq k (+ close 2))
    (if (null atom)
        (cons (list :lit ?{) start)
      ;; build expansion (reversed, to prepend onto nodes accumulator)
      (let ((out nil) (i 0))
        (while (< i minv) (setq out (cons atom out) i (1+ i)))
        (if (null maxv)
            (setq out (cons (list :star atom) out))
          (let ((extra (- maxv minv)))
            ;; The optional tail is one loop: an empty iteration ends it.
            ;; Independent :opt nodes wrongly allow empty then nonempty
            ;; iterations, changing both greediness and the final capture.
            (when (> extra 0)
              (setq out (cons (list :bounded atom extra) out)))))
        (cons out k)))))

(defun nlre--anchor-bol-p (pat i)
  "Whether the `^' at index I of PAT is an anchor, as in GNU."
  (or (= i 0)
      (and (>= i 2)
           (let ((p (- i 1)) (c (aref pat (1- i))))
             (when (eq c ?:)
               (while (and (> p 0) (<= ?0 (aref pat (1- p)) ?9))
                 (setq p (1- p)))
               (setq p (and (> p 1) (eq (aref pat (1- p)) ??)
                            (eq (aref pat (- p 2)) ?\()
                            (- p 2))
                     c ?\())
             (and p (memq c '(?\( ?|))
                  (let ((q p))
                    (while (and (> q 0) (eq (aref pat (1- q)) ?\\))
                      (setq q (1- q)))
                    (= (% (- p q) 2) 1)))))))

(defun nlre--parse-atom (pat i n)
  "Parse a single atom at I; return (NODE . newpos)."
  (let ((c (aref pat i)))
    (cond
     ((eq c ?.) (cons (list :any) (1+ i)))
     ;; GNU: an anchor only at the start (^) or end ($) of the pattern, a
     ;; group or an alternative; otherwise an ordinary character.
     ((eq c ?^) (cons (if (nlre--anchor-bol-p pat i) (list :bol) (list :lit c))
                      (1+ i)))
     ((eq c ?$) (cons (if (or (= (1+ i) n)
                              (and (< (+ i 2) n) (eq (aref pat (1+ i)) ?\\)
                                   (memq (aref pat (+ i 2)) '(?\) ?|))))
                          (list :eol) (list :lit c))
                      (1+ i)))
     ((eq c ?\[) (nlre--parse-set pat (1+ i) n))
     ((eq c ?\\)
      (when (= (1+ i) n)
        (signal 'invalid-regexp (list "Trailing backslash")))
      (let ((d (aref pat (1+ i))))
        (cond
         ((eq d ?\() ;; plain, shy, or explicitly numbered group
          (let ((k (+ i 2)) (shy nil) (explicit nil))
            (when (and (< k n) (eq (aref pat k) ?\?))
              (let ((m (1+ k)) (num nil))
                ;; GNU regex-emacs.c:2225-2229 rejects a leading zero,
                ;; including explicitly numbered group 0 and 01.
                (when (and (< m n) (eq (aref pat m) ?0))
                  (signal 'invalid-regexp (list "Invalid regular expression")))
                (while (and (< m n) (>= (aref pat m) ?0) (<= (aref pat m) ?9))
                  (setq num (+ (* (or num 0) 10) (- (aref pat m) ?0)))
                  ;; GNU's regnum_t is int; checked arithmetic rejects
                  ;; overflow here (regex-emacs.c:2233-2235).
                  (when (> num #x7fffffff)
                    (signal 'invalid-regexp (list "Regular expression too big")))
                  (setq m (1+ m)))
                (when (and (< m n) (eq (aref pat m) ?:))
                  (if num (setq explicit num) (setq shy t))
                  (setq k (1+ m)))))
            (let ((gn (cond (shy nil)
                            (explicit explicit)
                            (t (setq nlre--gcount (1+ nlre--gcount))
                               nlre--gcount))))
              (when (and explicit (> explicit nlre--gcount))
                (setq nlre--gcount explicit))
              (let* ((r (nlre--parse-alt pat k n))
                     (inner (car r)) (j (cdr r)))
                (unless (and (< (1+ j) n) (eq (aref pat j) ?\\)
                             (eq (aref pat (1+ j)) ?\)))
                  (signal 'invalid-regexp (list "Unmatched ( or \\(")))
                (setq j (+ j 2))
                ;; GNU's one-byte capture opcodes omit registers above
                ;; 255, while their logical numbers still affect later groups.
                (cons (if (or shy (> gn 255)) inner (list :group gn inner)) j)))))
         ((eq d ?{) (nlre--parse-brace nil pat (+ i 2) n))
         ((eq d ?w) (cons (list :word nil) (+ i 2)))
         ((eq d ?W) (cons (list :word t) (+ i 2)))
         ((eq d ?b) (cons (list :wordb nil) (+ i 2)))
         ((eq d ?B) (cons (list :wordb t) (+ i 2)))
         ((eq d ?<) (cons (list :wordedge nil) (+ i 2)))
         ((eq d ?>) (cons (list :wordedge t) (+ i 2)))
         ((and (eq d ?_) (< (+ i 2) n) (eq (aref pat (+ i 2)) ?<))
          (cons (list :symedge nil) (+ i 3)))
         ((and (eq d ?_) (< (+ i 2) n) (eq (aref pat (+ i 2)) ?>))
          (cons (list :symedge t) (+ i 3)))
         ((eq d ?s)
          (let ((j (+ i 2)) (class nil))
            (when (< j n) (setq class (aref pat j)) (setq j (1+ j)))
            (cons (list :syntax class nil) j)))
         ((eq d ?S)
          (let ((j (+ i 2)) (class nil))
            (when (< j n) (setq class (aref pat j)) (setq j (1+ j)))
            (cons (list :syntax class t) j)))
         ((memq d '(?c ?C))
          (setq nlre--saw-category-class t)
          (let ((j (+ i 2)))
            (unless (and (< j n) (<= #x20 (aref pat j) #x7e))
              (signal 'invalid-regexp (list "Invalid regular expression")))
            (cons (list :category (aref pat j) (eq d ?C)) (1+ j))))
         ;; \1 .. \9: back reference to a numbered group.
         ((and (>= d ?1) (<= d ?9))
          (when (> (- d ?0) nlre--gcount)
            (signal 'invalid-regexp (list "Invalid back reference")))
          (cons (list :backref (- d ?0)) (+ i 2)))
         ((eq d 96) (cons (list :bos) (+ i 2)))  ;; \` = beginning of string
         ((eq d 39) (cons (list :eos) (+ i 2)))  ;; \' = end of string
         ((eq d ?=) (cons (list :point) (+ i 2)))
         (t (cons (list :lit d) (+ i 2))))))
     (t (cons (list :lit c) (1+ i))))))

(defun nlre--posix-ranges (_name)
  "Return a list of (lo . hi) ranges for POSIX class NAME, nil if unknown."
  (cond
   (t nil)))

(defun nlre--set-kind-ranges (ranges multibyte)
  "Retain raw-byte identity when a set came from a unibyte pattern."
  (if multibyte ranges
    (let (out)
      (dolist (range ranges)
        (let ((lo (car range)) (hi (cdr range)))
          (if (< hi 128) (setq out (cons range out))
            (when (< lo 128)
              (setq out (cons (cons lo 127) out) lo 128))
            (setq out (cons (cons (+ #x3fff00 lo) (+ #x3fff00 hi)) out)))))
      (nreverse out))))

(defun nlre--parse-set (pat i n)
  "Parse a char class body (after the opening [) ; return (NODE . newpos)."
  (let ((neg nil) (ranges nil) (classes nil))
    (when (and (< i n) (eq (aref pat i) ?^)) (setq neg t i (1+ i)))
    ;; A leading ] is an ordinary member, and it can start a range ("[]-a]").
    (when (and (< i n) (eq (aref pat i) ?\]))
      (if (and (< (+ i 2) n) (eq (aref pat (1+ i)) ?-) (not (eq (aref pat (+ i 2)) ?\])))
          (setq ranges (cons (cons ?\] (aref pat (+ i 2))) ranges) i (+ i 3))
        (setq ranges (cons (cons ?\] ?\]) ranges) i (1+ i))))
    (let ((cont t) class-end)
      (while (and cont (< i n))
        (let ((c (aref pat i)))
          (cond
           ((eq c ?\]) (setq i (1+ i) cont nil))
           ;; POSIX class [:name:] -> expand to (lo . hi) ranges.
           ;; regex-emacs.c re_wctype_parse: without a later ":]" the `['
           ;; is an ordinary member; with one, NAME must be a known class.
           ((and (eq c ?\[) (< (1+ i) n) (eq (aref pat (1+ i)) ?:)
                 ;; Keep the terminator found by the validity probe: parsing
                 ;; the same class name need not scan its characters twice.
                 (progn
                   (setq class-end (+ i 2))
                   (while (and (< (1+ class-end) n)
                               (not (and (eq (aref pat class-end) ?:)
                                         (eq (aref pat (1+ class-end)) ?\]))))
                     (setq class-end (1+ class-end)))
                   (< (1+ class-end) n)))
            (let ((j class-end))
              (let ((name (substring pat (+ i 2) j)))
                (when (member name '("upper" "lower"))
                  (setq nlre--saw-posix-case-class t))
                (unless (member name '("digit" "xdigit" "ascii" "nonascii" "multibyte" "unibyte"
                                       "alpha" "alnum" "word" "upper" "lower"
                                       "space" "blank" "punct" "cntrl" "graph" "print"))
                  (signal 'invalid-regexp (list "Invalid character class name")))
                (setq ranges (append (nlre--posix-ranges name) ranges))
                (setq classes (cons name classes)))
              (setq i (+ j 2))))
           ((and (< (1+ i) n) (eq (aref pat (1+ i)) ?-)
                 (= (+ i 2) n))
            (signal 'invalid-regexp '("Premature end of regular expression")))
           ((and (< (+ i 2) n) (eq (aref pat (1+ i)) ?-) (not (eq (aref pat (+ i 2)) ?\])))
            (setq ranges (cons (cons c (aref pat (+ i 2))) ranges) i (+ i 3)))
           (t (setq ranges (cons (cons c c) ranges) i (1+ i))))))
      (when cont
        (signal 'invalid-regexp (list "Unmatched [ or [^"))))
    (let ((ascii t) (rs ranges))
      (while rs
        (when (>= (cdar rs) 128) (setq ascii nil))
        (setq rs (cdr rs)))
      (setq ranges (nreverse ranges))
      (when classes (setq classes (nreverse classes)))
      (cons (list :set neg (nlre--set-kind-ranges ranges
                                                 (multibyte-string-p pat))
                  classes ascii
                  (and ascii (nlre--ascii-set-plan ranges classes))) i))))

(defvar nlre--ascii-set-plans (make-hash-table :test 'equal)
  "Reusable ASCII bitmaps keyed by a parsed set's ranges and class names.")

(defvar nlre--ascii-set-plans (make-hash-table :test 'equal)
  "Reusable ASCII bitmaps keyed by a parsed set's ranges and class names.")

(defun nlre--ascii-set-plan (ranges classes)
  "Return default-fold ASCII bitmaps for fixed RANGES and CLASSES.
Each plan has exact and folded bitmaps, then four lazy native maps and
four lazy encoded maps for the combinations of fold and negation.
Syntax-dependent sets use live tables."
  (let* ((key (cons ranges classes))
         (plan (gethash key nlre--ascii-set-plans :missing)))
    (if (not (eq plan :missing)) plan
      (setq plan (nlre--ascii-set-plan-build ranges classes))
      (when (>= (hash-table-count nlre--ascii-set-plans) 256)
        (setq nlre--ascii-set-plans (make-hash-table :test 'equal)))
      (puthash key plan nlre--ascii-set-plans)
      plan)))

(defun nlre--ascii-set-plan-build (ranges classes)
  "Build the table-independent ASCII bitmaps for RANGES and CLASSES."
  (let ((all ranges) (names classes) (known t))
    (while (and names known)
      (let ((name (car names)))
        (setq all
              (append
               (cond
                ((equal name "alpha") '((65 . 90) (97 . 122)))
                ((equal name "alnum") '((48 . 57) (65 . 90) (97 . 122)))
                ((equal name "digit") '((48 . 57)))
                ((equal name "xdigit") '((48 . 57) (65 . 70) (97 . 102)))
                ((equal name "ascii") '((0 . 127)))
                ((equal name "blank") '((9 . 9) (32 . 32)))
                ((equal name "cntrl") '((0 . 31)))
                ((equal name "graph") '((33 . 126)))
                ((equal name "print") '((32 . 126)))
                (t (setq known nil) nil))
               all)))
      (setq names (cdr names)))
    (when known
      (let ((plain (make-string 128 0)) (folded (make-string 128 0)))
        (dolist (range all)
          (let ((c (car range)))
            (while (<= c (cdr range))
              (aset plain c 1)
              (aset folded (if (and (>= c ?A) (<= c ?Z)) (+ c 32) c) 1)
              (setq c (1+ c)))))
        (vector plain folded nil nil nil nil nil nil nil nil)))))

;; A fast plan is either a literal, or a finite language whose every variant
;; ends at `\\''.  The latter covers load-history and regexp-opt file names
;; without carrying the former general-purpose finite matcher in the image.

(defvar nlre--plan-limit 256)

(defvar nlre--plan-count 0)

(defvar nlre--plan-failed nil)

(defvar nlre--pattern-multibyte t)

(defun nlre--ascii-text-p (text)
  (let ((i 0) (n (length text)) (ok t))
    (while (and ok (< i n))
      (when (>= (aref text i) 128) (setq ok nil))
      (setq i (1+ i)))
    ok))

(defun nlre--ascii-fold-text (text)
  (let ((i 0) (n (length text)) (out ""))
    (while (< i n)
      (let ((c (aref text i)))
        (setq out (concat out (char-to-string
                               (if (and (>= c ?A) (<= c ?Z)) (+ c 32) c)))))
      (setq i (1+ i)))
    out))

(defvar nlre--fast-plan-hits 0)

;; Fragment: [ATOMS CAPS BOS-OFFSET].  An atom is a literal
;; character or (:set RANGES); sets stay compact rather than expanding.
;;
;; ATOMS is stored in REVERSE match order (Doc T48d).  `nlre--plan-cat'
;; combines two fragments A then B by consing B's (typically short,
;; freshly-expanded) reversed atoms onto A's already-reversed atoms,
;; which are shared untouched -- the large, growing side of a
;; cross-product never gets copied.  Storing atoms forward instead would
;; force copying whichever side comes first (A, the growing
;; accumulator) at every combine; that copy, plus this runtime's own
;; fixed per-call cost for `append', is what made cold-compiling an
;; anchored multi-group pattern like the load-history shape
;; (`\\(\\`\\|/\\)NAME\\(\\.elc\\|\\.el\\|\\.so\\|\\)\\(\\.gz\\)?\\'')
;; cost far more than its final ~16 variants should need.  The only
;; reader of a fragment's ATOMS in forward order is `nlre--suffix-plan',
;; which un-reverses once per finished variant.

(defun nlre--plan-new (atoms caps bos)
  (setq nlre--plan-count (1+ nlre--plan-count))
  (when (> nlre--plan-count nlre--plan-limit)
    (setq nlre--plan-failed t))
  (vector atoms caps bos))

(defun nlre--plan-empty (ng)
  (nlre--plan-new nil (make-vector ng nil) nil))

;; Fresh copy of FRESH consed onto TAIL (TAIL shared, never mutated).
;; `cons'/`setcdr' cost far less per call here than `append' (Doc T48d).

(defun nlre--plan-prepend (fresh tail)
  (if (null fresh) tail
    (let* ((head (cons (car fresh) nil)) (last head) (rest (cdr fresh)))
      (while rest
        (let ((cell (cons (car rest) nil)))
          (setcdr last cell) (setq last cell rest (cdr rest))))
      (setcdr last tail)
      head)))

(defun nlre--plan-cat (a b)
  (let* ((off (length (aref a 0))) (ca (aref a 1)) (cb (aref b 1))
         (n (length ca)) (caps (make-vector n nil)) (i 0)
         (ab (aref a 2)) (bb (aref b 2))
         (bb (and bb (+ off bb))))
    (when (and ab bb (/= ab bb)) (setq nlre--plan-failed t))
    (while (< i n)
      (let ((x (aref ca i)) (y (aref cb i)))
        (aset caps i (if y (cons (+ off (car y)) (+ off (cdr y))) x)))
      (setq i (1+ i)))
    (nlre--plan-new (nlre--plan-prepend (aref b 0) (aref a 0)) caps (or ab bb))))

(defun nlre--plan-cross (as bs)
  (let (out)
    (while (and as (not nlre--plan-failed))
      (let ((ys bs))
        (while (and ys (not nlre--plan-failed))
          (setq out (cons (nlre--plan-cat (car as) (car ys)) out)
                ys (cdr ys))))
      (setq as (cdr as)))
    (nreverse out)))

(defun nlre--plan-seq (nodes ng)
  ;; A run of consecutive single-atom nodes (a literal character, or a
  ;; non-negated character set kept compact rather than expanded here --
  ;; the common case of a literal substring) always yields exactly one
  ;; fragment, with no cross-product branching at all -- so build it
  ;; directly in one pass instead of paying one
  ;; `nlre--plan-cross'/`nlre--plan-cat' call per character (Doc T48d).
  ;; Consing each atom's value onto ATOMS while scanning forward
  ;; produces the reversed order `nlre--plan-cat' expects, with no
  ;; separate reverse step.
  (let ((out (list (nlre--plan-empty ng))))
    (while (and nodes (not nlre--plan-failed))
      (let* ((tag (car (car nodes)))
             (single (or (eq tag :lit)
                         (and (eq tag :set) (not (nth 1 (car nodes)))
                              (null (nth 3 (car nodes)))))))
        (if single
            (let ((atoms nil))
              (while (and nodes
                          (let ((tag (car (car nodes))))
                            (or (eq tag :lit)
                           (and (eq tag :set) (not (nth 1 (car nodes)))
                                     (null (nth 3 (car nodes)))))))
                (setq atoms (cons (if (eq (car (car nodes)) :lit)
                                      (nth 1 (car nodes))
                                    (list :set (nth 2 (car nodes))))
                                  atoms)
                      nodes (cdr nodes)))
              (setq out (nlre--plan-cross
                         out (list (nlre--plan-new atoms (make-vector ng nil) nil)))))
          (setq out (nlre--plan-cross out (nlre--plan-expand (car nodes) ng))
                nodes (cdr nodes)))))
    out))

(defun nlre--plan-expand (node ng)
  (let ((tag (car node)))
    (cond
     ((eq tag :lit)
      (list (nlre--plan-new (list (nth 1 node))
                            (make-vector ng nil) nil)))
     ((eq tag :set)
      (if (or (nth 1 node) (nth 3 node))
          (progn (setq nlre--plan-failed t) nil)
        (list (nlre--plan-new (list (list :set (nth 2 node)))
                              (make-vector ng nil) nil))))
     ((eq tag :bos)
      (list (nlre--plan-new nil (make-vector ng nil) 0)))
     ((eq tag :seq) (nlre--plan-seq (nth 1 node) ng))
     ((eq tag :alt)
      ;; Process branches in reverse (once; there are few of them) and
      ;; prepend each per-branch fragment-list onto the accumulator, so
      ;; only ever-small per-branch chunks get copied -- never the
      ;; growing accumulator (same rationale as `nlre--plan-cat',
      ;; applied to lists of fragments instead of atoms).
      (let ((branches (reverse (nth 1 node))) out)
        (while (and branches (not nlre--plan-failed))
          (setq out (nlre--plan-prepend (nlre--plan-seq (car branches) ng) out)
                branches (cdr branches)))
        out))
     ((eq tag :group)
      (let ((xs (nlre--plan-expand (nth 2 node) ng)) (gn (nth 1 node)))
        (let ((rest xs))
          (while rest
            (aset (aref (car rest) 1) gn
                  (cons 0 (length (aref (car rest) 0))))
            (setq rest (cdr rest))))
        xs))
     ((eq tag :opt)
      (append (nlre--plan-expand (nth 1 node) ng)
              (list (nlre--plan-empty ng))))
     ((eq tag :lazyopt)
      (cons (nlre--plan-empty ng) (nlre--plan-expand (nth 1 node) ng)))
     (t (setq nlre--plan-failed t) nil))))

(defun nlre--fold-text (s fold)
  (if (not fold) s
    (let ((i 0) (n (length s)) (out ""))
      (while (< i n)
        (setq out (concat out (char-to-string
                               (nlre--translate-char
                                (aref s i) nlre--translate-table))))
        (setq i (1+ i)))
      out)))

(defun nlre--atom-strings (atoms)
  (let ((out (list "")))
    (while (and atoms (not nlre--plan-failed))
      (let ((prefixes out) next (atom (car atoms)))
        (while prefixes
          (if (integerp atom)
              (setq next (cons (concat (car prefixes)
                                       (char-to-string atom)) next))
            (let ((ranges (nth 1 atom)))
              (while ranges
                (let ((c (car (car ranges))) (hi (cdr (car ranges))))
                  (while (<= c hi)
                    (setq nlre--plan-count (1+ nlre--plan-count)
                          next (cons (concat (car prefixes)
                                             (char-to-string c)) next)
                          c (1+ c))))
                (setq ranges (cdr ranges)))))
          (setq prefixes (cdr prefixes)))
        (setq out (nreverse next) atoms (cdr atoms))
        (when (> nlre--plan-count nlre--plan-limit)
          (setq nlre--plan-failed t))))
    out))

(defun nlre--suffix-entry-add (entry xs)
  "Insert ENTRY into XS by decreasing suffix length."
  (let ((n (length (car entry))))
  (cond ((null xs) (list entry))
          ((>= n (length (car (car xs)))) (cons entry xs))
          (t (cons (car xs) (nlre--suffix-entry-add entry (cdr xs)))))))

(defun nlre--suffix-bucket-add (table entry)
  (let* ((text (car entry)) (len (length text))
         (last (aref text (1- len)))
         (key (if (= len 1) last
                (+ last (* 1114112 (1+ (aref text (- len 2))))))))
    (puthash key (nlre--suffix-entry-add entry (gethash key table)) table)))

(defun nlre--literal-text (ast)
  (and (eq (car ast) :seq)
       (let ((nodes (nth 1 ast)) (out "") (ok t))
         (while (and nodes ok)
           (if (eq (car (car nodes)) :lit)
               (setq out (concat out (char-to-string (nth 1 (car nodes))))
                     nodes (cdr nodes))
             (setq ok nil)))
         (and ok out))))

(defun nlre--pattern-kind-text (text)
  "Return TEXT with the byte/multibyte kind of the current pattern."
  (if nlre--pattern-multibyte
      ;; ASCII fragments otherwise lose the source's multibyte flag.
      (if (multibyte-string-p text) text (string-to-multibyte text))
    ;; Converting TEXT directly would encode U+00E9 as two bytes instead of
    ;; recovering raw byte 233, so append every parsed character as one byte.
    (let ((i 0) (n (length text)) (out (unibyte-string)))
      (while (< i n)
        (let ((c (aref text i)))
          (setq out (concat out (unibyte-string
                                (if (>= c #x3fff80) (- c #x3fff00) c)))))
        (setq i (1+ i)))
      out)))

(defun nlre--suffix-plan-build (variants fold tag &optional greedy-group)
  (when (and variants (not nlre--plan-failed))
    (let ((ends (make-hash-table :test 'equal)) empty
          (ascii-ends (make-hash-table :test 'equal)) ascii-empty
          (ascii-only t) contains-set all (xs (reverse variants))
          (simple-caps (and (eq tag :greedy-suffix) (eq greedy-group 1))))
      (while (and xs (not nlre--plan-failed))
        (let ((v (car xs))
              (strings (nlre--atom-strings (reverse (aref (car xs) 0)))))
          (dolist (atom (aref v 0))
            (when (and (consp atom) (eq (car atom) :set))
              (setq contains-set t)))
          (while strings
            (let* ((raw (nlre--pattern-kind-text (car strings)))
                   (ascii (nlre--ascii-fold-text raw))
                   (len (length raw)) (entry (cons raw v))
                   (ascii-entry (cons ascii v)))
              (let* ((caps (aref v 1))
                     (span (and (= (length caps) 3) (aref caps 2))))
                (unless (and span (null (aref caps 1))
                             (= (car span) 0) (= (cdr span) len))
                  (setq simple-caps nil)))
              (unless (nlre--ascii-text-p raw) (setq ascii-only nil))
              (setq all (cons entry all))
              (if (= len 0)
                  (setq empty (cons entry empty)
                        ascii-empty (cons ascii-entry ascii-empty))
                (nlre--suffix-bucket-add ends entry)
                (nlre--suffix-bucket-add ascii-ends ascii-entry))
              (setq strings (cdr strings)))))
        (setq xs (cdr xs)))
      (and (not nlre--plan-failed)
           (vector tag ends fold empty greedy-group all
                   ascii-ends ascii-empty ascii-only
                   nlre--pattern-multibyte contains-set simple-caps)))))

(defun nlre--suffix-plan (ast ng fold)
  (let ((nodes (and (eq (car ast) :seq) (nth 1 ast))))
    (when (and nodes (eq (car (car (last nodes))) :eos))
      (let ((nlre--plan-count 0) (nlre--plan-failed nil))
        (nlre--suffix-plan-build
         (nlre--plan-seq (butlast nodes) ng) fold :suffix)))))

(defun nlre--string-match-literal-suffix (regexp)
  "Return the nonempty ASCII suffix equivalent to REGEXP, or nil."
  (let ((plan (aref (nlre--compiled-pattern regexp) 2)))
    (when (and plan (eq (aref plan 0) :suffix)
               (null (aref plan 2)) (aref plan 8))
      (let ((entries (aref plan 5)))
        (when (and entries (null (cdr entries))
                   (> (length (caar entries)) 0)
                   (null (aref (cdar entries) 2)))
          (caar entries))))))

(defun nlre--greedy-suffix-plan (ast ng fold)
  "Plan exactly \\=` GROUP(.*) FINITE-SUFFIX \\=' without backtracking."
  (let ((nodes (and (eq (car ast) :seq) (nth 1 ast))))
    (when (and (= (length nodes) 4)
               (eq (car (nth 0 nodes)) :bos)
               (eq (car (nth 1 nodes)) :group)
               (eq (car (nth 3 nodes)) :eos))
      (let* ((greedy (nth 1 nodes))
             (body (nth 2 greedy))
             (body-nodes (and (eq (car body) :seq) (nth 1 body)))
             (star (and (= (length body-nodes) 1) (car body-nodes))))
        (when (and star (eq (car star) :star)
                   (eq (car (nth 1 star)) :any))
          (let ((nlre--plan-count 0) (nlre--plan-failed nil))
            (nlre--suffix-plan-build
             (nlre--plan-seq (list (nth 2 nodes)) ng)
             fold :greedy-suffix (nth 1 greedy))))))))

;; A single fixed-width atom with no group/anchor/quantifier (one bare
;; `.', `[...]', `\w'/`\W', `\s-'/`\S-', or literal char) matches the same
;; way `nlre--match-atom1' already does for one candidate position, so
;; scanning positions directly is cheap and needs no new matching logic;
;; the tags listed here are exactly the ones `nlre--match-atom1' returns
;; `(1+ pos)' for on a hit -- always exactly one character wide -- so the
;; caller can compute the match end as START+1 without re-deriving it.
;; `:group' is deliberately excluded: it is how this parser tracks capture
;; groups, so keeping it out of this whitelist keeps `ng' at 1 whenever the
;; fast plan applies (no capture bookkeeping needed).

(defun nlre--single-atom-node (ast)
  "If AST is exactly one fixed-width, capture-free, quantifier-free atom,
return that atom node; else nil."
  (and (eq (car ast) :seq)
       (let ((nodes (nth 1 ast)))
         (and nodes (null (cdr nodes))
              (memq (car (car nodes)) '(:lit :any :set :word :space :syntax))
              (car nodes)))))

;; ---- prefilter: cheap rejections before the backtracker ----
;;
;; Every backtracker step costs tens of microseconds in the interpreter, so a
;; pattern that cannot match must be rejected before it runs wherever that is
;; cheap to prove, as GNU regex.c does with its anchoring and fastmap.  Tramp's
;; `file-name-handler-alist' regexps start with `\(?:\`/\)' and are tried on
;; every file name: they were run at every start position, 11-15 ms per call.
;; The prefilter is (ANCHORED PREFIX REQUIRED):
;; - ANCHORED: every match starts with \`, so only position 0 can match;
;; - PREFIX: literal characters an anchored match must start with;
;; - REQUIRED: characters every match must contain somewhere.
;; Literals are kept only when case folding cannot change them.

(defun nlre--node-anchored-p (node)
  "Non-nil when every match of NODE must begin with \\=`."
  (let ((tag (car node)))
    (cond ((eq tag :bos) t)
          ((eq tag :seq) (nlre--nodes-anchored-p (nth 1 node)))
          ((eq tag :group) (nlre--node-anchored-p (nth 2 node)))
          ((eq tag :alt)
           (let ((branches (nth 1 node)) (ok (consp (nth 1 node))))
             (while (and ok branches)
               (unless (nlre--nodes-anchored-p (car branches)) (setq ok nil))
               (setq branches (cdr branches)))
             ok))
          (t nil))))

(defun nlre--nodes-anchored-p (nodes)
  "Non-nil when every match of the node list NODES must begin with \\=`."
  (and (consp nodes) (nlre--node-anchored-p (car nodes))))

(defun nlre--fold-stable-p (c fold)
  "Non-nil when character C matches only itself under FOLD.
Folding, that is an ASCII non-letter.  Above ASCII the case tables
decide, and a character can be the fold of another without folding to
it: C's own upcase and downcase being C proves nothing about the
characters that downcase to C."
  (or (not fold)
      (and (eq fold :portable) (< c 128)
           (not (and (>= c ?a) (<= c ?z)))
           (not (and (>= c ?A) (<= c ?Z))))))

(defun nlre--anchored-prefix (nodes fold)
  "Split an anchored NODES into (PREFIX-CHARS . REST-NODES).
PREFIX-CHARS are the literal characters every match starts with; leading
groups whose body is a sequence are opened, and collection stops at the
first node that is not \\=` or a fold-stable literal.  REST-NODES are the
nodes that consume everything after the prefix."
  (let ((out nil) (todo nodes) (done nil))
    (while (and todo (not done))
      (let* ((nd (car todo)) (tag (car nd)))
        (cond ((eq tag :bos) (setq todo (cdr todo)))
              ((and (eq tag :lit) (nlre--fold-stable-p (nth 1 nd) fold))
               (setq out (cons (nth 1 nd) out) todo (cdr todo)))
              ((eq tag :seq) (setq todo (append (nth 1 nd) (cdr todo))))
              ((and (eq tag :group) (eq (car (nth 2 nd)) :seq))
               (setq todo (append (nth 1 (nth 2 nd)) (cdr todo))))
              (t (setq done t)))))
    (cons (nreverse out) todo)))

(defun nlre--node-ends-eos-p (node)
  "Non-nil when every match of NODE ends with \\='."
  (let ((tag (car node)))
    (cond ((eq tag :eos) t)
          ((eq tag :seq) (nlre--nodes-end-eos-p (nth 1 node)))
          ((eq tag :group) (nlre--node-ends-eos-p (nth 2 node)))
          ((eq tag :alt)
           (let ((branches (nth 1 node)) (ok (consp (nth 1 node))))
             (while (and ok branches)
               (unless (nlre--nodes-end-eos-p (car branches)) (setq ok nil))
               (setq branches (cdr branches)))
             ok))
          (t nil))))

(defun nlre--nodes-end-eos-p (nodes)
  (and (consp nodes) (nlre--node-ends-eos-p (car (last nodes)))))

;; Prefilter probes cost one `string-search' each.  A loop over the
;; subject's characters cost the byte-code VM about 170 us a character, ten
;; times the backtracker's work it was meant to save on tramp's file names.

(defconst nlre--probe-chars "/ .\n-_:\t"
  "Characters tested as prefilter probes, the ones most common in file
names and text first.")

(defun nlre--atoms (node)
  "The atoms of NODE that consume a character, or t when NODE holds a back
reference, whose text no atom describes, or a node this does not know."
  (let ((tag (car node)))
    (cond
     ((memq tag '(:bos :eos :bol :eol :wordb :wordedge :symedge)) nil)
     ((memq tag '(:lit :any :set :word :space :syntax)) (list node))
     ((memq tag '(:seq :alt :group :star :plus :opt :lazystar :lazyplus :lazyopt :bounded))
      (let ((children (cond ((eq tag :seq) (nth 1 node))
                            ((eq tag :alt) (apply #'append (nth 1 node)))
                            ((eq tag :group) (list (nth 2 node)))
                            (t (list (nth 1 node)))))
            (out nil))
        (while (and children (not (eq out t)))
          (let ((sub (nlre--atoms (car children))))
            (setq out (if (eq sub t) t (append sub out))))
          (setq children (cdr children)))
        out))
     (t t))))

(defun nlre--forbidden-probes (nodes fold)
  "Up to three of `nlre--probe-chars' that no atom of NODES consumes, as
one-character strings; nil when NODES' atoms are not all known.  Each
atom is tested with the matcher's own `nlre--match-atom1', so case
folding and dynamic syntax predicates are excluded.  :portable FOLD permits
ASCII punctuation proofs for the default fold, with live POSIX class guards.
The caller must disable those proofs whenever a canonical table is installed."
  (let ((atoms nil) (unknown (and fold (not (eq fold :portable)))) classes)
    (dolist (x nodes)
      (let ((a (nlre--atoms x)))
        (if (eq a t) (setq unknown t)
          (dolist (atom a)
            (unless (or (memq (car atom) '(:lit :any))
                        (and (eq (car atom) :set)
                             (or (eq fold :portable) (null (nth 3 atom)))))
              (setq unknown t))
            (when (eq (car atom) :set)
              (dolist (name (nth 3 atom))
                ;; GNU's ASCII class bitmaps are fixed for these names.
                ;; Syntax/case-dependent classes still need a live guard.
                (unless (or (member name '("alpha" "alnum" "digit" "xdigit"
                                           "ascii" "blank" "cntrl" "graph" "print"))
                            (member name classes))
                  (setq classes (cons name classes))))))
          (setq atoms (append a atoms)))))
    (unless unknown
      (let ((nlre--fold nil) (nlre--match-end-limit nil)
            (probes nil) (i 0) (n (length nlre--probe-chars)))
        (while (and (< i n) (< (length probes) 3))
          (let ((s (char-to-string (aref nlre--probe-chars i))) (as atoms) (ok nil))
            (while (and as (not ok))
              (when (nlre--match-atom1 (car as) s 0 1) (setq ok t))
              (setq as (cdr as)))
            (unless ok
              (setq probes
                    (cons (if (and (eq fold :portable) classes)
                              (cons s (mapcar
                                       (lambda (name)
                                         (cons name (and (nlre--posix-class-p
                                                         name (aref s 0)) t)))
                                       classes))
                            s)
                          probes))))
          (setq i (1+ i)))
        (nreverse probes)))))

(defun nlre--char-intersection (a b)
  (let ((out nil))
    (dolist (c a) (when (memq c b) (setq out (cons c out))))
    out))

(defun nlre--required-chars (node fold)
  "Fold-stable characters every match of NODE contains, as a list."
  (let ((tag (car node)))
    (cond
     ((eq tag :lit)
      (and (nlre--fold-stable-p (nth 1 node) fold) (list (nth 1 node))))
     ((eq tag :seq)
      (let ((acc nil))
        (dolist (x (nth 1 node))
          (dolist (c (nlre--required-chars x fold))
            (unless (memq c acc) (setq acc (cons c acc)))))
        acc))
     ((eq tag :alt)
      (let ((branches (nth 1 node)) (acc nil) (first t))
        (while branches
          (let ((r (nlre--required-chars (list :seq (car branches)) fold)))
            (setq acc (if first r (nlre--char-intersection acc r)) first nil))
          (setq branches (if acc (cdr branches) nil)))
        acc))
     ((eq tag :group) (nlre--required-chars (nth 2 node) fold))
     ((memq tag '(:plus :lazyplus)) (nlre--required-chars (nth 1 node) fold))
     (t nil))))

(defun nlre--prefilter (ast fold)
  "Return (ANCHORED PREFIX REQUIRED PROBES) for AST, or nil when none applies.
PROBES is set only for patterns anchored at both ends (\\=` ... \\='): a
match then spans the whole string, so any character after PREFIX that no
remaining atom consumes rules the string out.  PROBES lists up to three
such characters (`nlre--forbidden-probes')."
  (let* ((nodes (nlre--seq-nodes ast))
         (anchored (nlre--nodes-anchored-p nodes))
         (split (and anchored (nlre--anchored-prefix nodes fold)))
         (prefix (car split))
         (probes (and anchored (nlre--nodes-end-eos-p nodes)
                      (nlre--forbidden-probes (cdr split) fold)))
         (required (nlre--required-chars ast fold)))
    (dolist (c prefix) (setq required (delq c required)))
    (and (or anchored required)
         (list anchored (and prefix (apply #'string prefix))
               (mapcar #'char-to-string required)
               probes))))

(defun nlre--prefilter-reject-p (pre string i n)
  "Non-nil when prefilter PRE proves no match of STRING starts at or after I."
  (or (and (car pre)
           (or (> i 0)
               (let* ((prefix (nth 1 pre)) (k (length prefix)) (bad (> k n)))
                 (while (and (not bad) (> k 0))
                   (setq k (1- k))
                   (unless (eq (aref prefix k) (aref string k)) (setq bad t)))
                 bad)))
      (let ((required (nth 2 pre)) (miss nil))
        (while (and required (not miss))
          (unless (string-search (car required) string i) (setq miss t))
          (setq required (cdr required)))
        miss)
      ;; Only a pattern anchored at both ends has probes, and it reaches
      ;; here with I = 0 and its prefix matched.
      (let ((probes (nth 3 pre)) (k (length (nth 1 pre))) (hit nil))
        (while (and probes (not hit))
          (let* ((probe (car probes))
                 (text (if (consp probe) (car probe) probe)))
            (when (string-search text string k)
              (let ((guards (and (consp probe) (cdr probe))) (valid t))
                (while (and guards valid)
                  (unless (eq (cdar guards)
                              (and (nlre--posix-class-p (caar guards) (aref text 0)) t))
                    (setq valid nil))
                  (setq guards (cdr guards)))
                (setq hit valid))))
          (setq probes (cdr probes)))
        hit)))

(defun nlre--regexp-storage-bytes (text)
  "Return GNU's internal bytes of TEXT, including raw-byte escapes."
  (if (not (multibyte-string-p text)) text
    (let ((i 0) (n (length text)) pieces)
      (while (< i n)
        (let ((c (aref text i)))
          (setq pieces
                (cons (if (>= c #x3fff80)
                          (unibyte-string (+ #xc0 (ash (- c #x3fff80) -6))
                                          (+ #x80 (logand c 63)))
                        (with-suppressed-warnings ((obsolete string-as-unibyte))
                          (string-as-unibyte (char-to-string c))))
                      pieces)))
        (setq i (1+ i)))
      (apply #'concat (nreverse pieces)))))

(defun nlre--expand-search-spaces (pat spaces)
  "Substitute SPACES for maximal literal-space runs in PAT."
  (if (not (stringp spaces)) pat
    ;; GNU compiles the inserted bytes with PAT's multibyte flag.  A
    ;; Unicode SPACES string in a unibyte pattern therefore contributes
    ;; its UTF-8 bytes, rather than a decoded Unicode character.
    (when (not (multibyte-string-p pat))
      (setq spaces (nlre--regexp-storage-bytes spaces)))
    (let ((i 0) (n (length pat)) (out "") (in-class nil) (in-repeat nil))
      (while (< i n)
        (let ((c (aref pat i)))
          (cond
           ((and (eq c ?\\) (< (1+ i) n))
            (let ((next (aref pat (1+ i))))
              (setq out (concat out (substring pat i (+ i 2))))
              (cond ((and (not in-class) (eq next ?{)) (setq in-repeat t))
                    ((and in-repeat (eq next ?})) (setq in-repeat nil)))
              (setq i (+ i 2))))
           ((and (not in-repeat) (eq c ?\[))
            (setq in-class t out (concat out "[") i (1+ i)))
           ((and in-class (eq c ?\]))
            (setq in-class nil out (concat out "]") i (1+ i)))
           ((and (not in-class) (not in-repeat) (eq c 32))
            (let ((begin i))
              (while (and (< i n) (eq (aref pat i) 32)) (setq i (1+ i)))
              (setq out
                    (concat out
                            (if (and (< i n)
                                     (or (memq (aref pat i) '(?* ?+ ??))
                                         (and (eq (aref pat i) ?\\) (< (1+ i) n)
                                              (eq (aref pat (1+ i)) ?{))))
                                (substring pat begin i)
                              spaces)))))
           (t
            (setq out (concat out (substring pat i (1+ i))) i (1+ i))))))
      out)))

(defun nlre--quick-reject-plan (pre)
  "Pick a sufficient portable rejection witness from PRE.
Required characters need no prefix test. An unguarded forbidden character
after the fixed prefix is impossible in any complete anchored match."
  (if (nth 2 pre)
      (vector :missing (car (nth 2 pre)))
    (let ((probes (nth 3 pre)) result)
      (while (and probes (not result))
        (when (stringp (car probes))
          (setq result (vector :forbidden (car probes) (length (nth 1 pre)))))
        (setq probes (cdr probes)))
      result)))

(defun nlre--syntax-run-classes (node)
  "Return NODE's positive one-character syntax alternatives, or nil.
Only syntax designators are retained; no syntax-table contents are read."
  (cond
   ((and (eq (car node) :syntax) (not (nth 2 node)))
    (list (if (eq (nth 1 node) ?-) 32 (nth 1 node))))
   ((eq (car node) :seq)
    (and (= (length (nth 1 node)) 1)
         (nlre--syntax-run-classes (car (nth 1 node)))))
   ((eq (car node) :alt)
    (let ((branches (nth 1 node)) (valid t) classes)
      (while (and branches valid)
        (let ((part (nlre--syntax-run-classes (list :seq (car branches)))))
          (if part (setq classes (append part classes)) (setq valid nil)))
        (setq branches (cdr branches)))
      (and valid classes)))))

(defun nlre--syntax-run-plan (ast)
  "Plan a whole-string greedy syntax run with at most one capture.
Every alternative consumes one character and has no internal captures, so
branch choice cannot affect a later match or the last repeated capture."
  (let ((nodes (and (eq (car ast) :seq) (nth 1 ast))))
    (when (and (= (length nodes) 3)
               (eq (car (nth 0 nodes)) :bos)
               (memq (car (nth 1 nodes)) '(:star :plus))
               (eq (car (nth 2 nodes)) :eos))
      (let* ((repeat (nth 1 nodes))
             (body (nth 1 repeat))
             (group-p (eq (car body) :group))
             (group (and group-p (nth 1 body)))
             (classes (and (or (not group-p) (and (integerp group) (> group 0)))
                           (nlre--syntax-run-classes
                            (if group-p (nth 2 body) body)))))
        (and classes (vector :syntax-run classes group
                             (if (eq (car repeat) :plus) 1 0)))))))

;; GNU's fastmap skips start positions that cannot begin a match.  This
;; returns a 128-slot vector (1 = a match may start with that ASCII character)
;; for the default case fold or no fold, or nil when the first character of a
;; match is not fully described by literals, ASCII sets and their
;; alternations (non-ASCII literals, nullable or anchored starts, syntax
;; classes, backreferences).  Subject characters >= 128 are never skipped.

(defun nlre--first-map-fill (node v fold &optional ascii-only)
  "Set V for every ASCII start of NODE; return nil if NODE is not handled.
ASCII-ONLY requires every consuming start to be an ASCII literal or range
before case translation."
  (let ((tag (car node)))
    (cond
     ((eq tag :lit)
      (let ((c (nth 1 node)))
        (and (integerp c) (< c 128)
             (progn
               (aset v c 1)
               (when (and fold (>= c ?A) (<= c ?Z)) (aset v (+ c 32) 1))
               (when (and fold (>= c ?a) (<= c ?z)) (aset v (- c 32) 1))
               t))))
     ((eq tag :set)
      (let ((bm (and (or (not ascii-only)
                         (and (not (nth 1 node)) (not (nth 3 node))))
                     (nth 5 node)))
            (neg (nth 1 node)) (c 0) (ok t))
        (when bm
          (while (< c 128)
            (let* ((l (if (and fold (>= c ?A) (<= c ?Z)) (+ c 32) c))
                   (m (eq (aref (aref bm (if fold 1 0)) l) 1)))
              (when (if neg (not m) m) (aset v c 1)))
            (setq c (1+ c))))
        (and bm ok)))
     ((eq tag :group) (nlre--first-map-fill (nth 2 node) v fold ascii-only))
     ((memq tag '(:plus :lazyplus)) (nlre--first-map-fill (nth 1 node) v fold ascii-only))
     ((eq tag :seq)
      (let ((children (nth 1 node)))
        (while (and ascii-only
                    (memq (caar children)
                          '(:bos :eos :bol :eol :wordb :wordedge :symedge)))
          (setq children (cdr children)))
        (and children (nlre--first-map-fill (car children) v fold ascii-only))))
     ((eq tag :alt)
      (let ((branches (nth 1 node)) (ok (nth 1 node)))
        (while (and branches ok)
          (setq ok (and (car branches)
                        (nlre--first-map-fill (list :seq (car branches)) v fold ascii-only)))
          (setq branches (cdr branches)))
        ok))
     (t nil))))

(defun nlre--first-map (ast fold)
  (let ((v (make-vector 128 0)))
    (and (nlre--first-map-fill ast v fold) v)))

;; A pattern that is one ASCII character set repeated (`[0-9]+', `[a-z]*', no
;; captures) is a run scan: find the first member and extend while members
;; follow.  Membership for ASCII characters comes from a 128-slot vector built
;; with the default fold, so it applies only while no case table replaces the
;; fold; other characters ask the ordinary set matcher.

(defun nlre--setrun-plan (ast fold)
  (let* ((nodes (and (eq (car ast) :seq) (nth 1 ast)))
         (rep (and nodes (null (cdr nodes)) (car nodes)))
         (set (and rep (memq (car rep) '(:plus :star)) (nth 1 rep)))
         (bm (and set (eq (car set) :set) (nth 5 set))))
    (when bm
      (let ((v (make-vector 128 0)) (c 0) (neg (nth 1 set)))
        (while (< c 128)
          (let* ((l (if (and fold (>= c ?A) (<= c ?Z)) (+ c 32) c))
                 (m (eq (aref (aref bm (if fold 1 0)) l) 1)))
            (when (if neg (not m) m) (aset v c 1)))
          (setq c (1+ c)))
        (vector :setrun v set (if (eq (car rep) :plus) 1 0))))))

(defun nlre--setrun-match (plan string start n)
  "Return (START . END) of the first run of PLAN's set at or after START."
  (let ((v (aref plan 1)) (node (aref plan 2))
        (unibyte (not (multibyte-string-p string)))
        (i start) (j nil))
    (when (= (aref plan 3) 1)
      (while (and (< i n)
                  (let ((c (aref string i)))
                    (not (if (< c 128) (eq (aref v c) 1)
                           (nlre--set-node-match node c unibyte)))))
        (setq i (1+ i))))
    (when (<= i n)
      (setq j i)
      (while (and (< j n)
                  (let ((c (aref string j)))
                    (if (< c 128) (eq (aref v c) 1)
                      (nlre--set-node-match node c unibyte))))
        (setq j (1+ j)))
      (and (or (= (aref plan 3) 0) (> j i)) (cons i j)))))

(defun nlre--setrun-at (plan string pos limit)
  "Return the end of PLAN's set run starting exactly at POS, or nil."
  (let ((v (aref plan 1)) (node (aref plan 2))
        (unibyte (not (multibyte-string-p string)))
        (j pos))
    (when (<= pos limit)
      (while (and (< j limit)
                  (let ((c (aref string j)))
                    (if (< c 128) (eq (aref v c) 1)
                      (nlre--set-node-match node c unibyte))))
        (setq j (1+ j)))
      (and (or (= (aref plan 3) 0) (> j pos)) j))))

(defun nlre--parse-tree (pat spaces)
  "Return the parsed input for PAT, expanding SPACES if needed.
Native compilation uses only the tree.  A subsequent portable fallback
can reuse the latest parse when it needs portable matching plans."
  (let ((last nlre--parse-tree-last)
        (multibyte (multibyte-string-p pat))
        (spaces (and (stringp spaces) spaces)))
    (if (and last (eq multibyte (aref last 1))
             (equal spaces (aref last 2))
             (or (null spaces)
                 (eq (multibyte-string-p spaces) (multibyte-string-p (aref last 2))))
             (string= pat (aref last 0)))
        last
      (let* ((pattern (copy-sequence pat))
             (spaces (and spaces (copy-sequence spaces)))
             (source (nlre--expand-search-spaces pattern spaces))
             (nlre--gcount 0)
             (ast (nlre--parse source)))
        (setq nlre--parse-tree-last
              (vector pattern multibyte spaces source ast (1+ (min nlre--gcount 255))))))))

(defun nlre--starter-context-dependent-p (pat)
  "Non-nil when PAT needs context unavailable to a snapshot candidate scan.
Skip escaped backslashes.  Escapes inside sets may conservatively decline
the shortcut too.  Line and buffer anchors retain their exact subject
context in the full matcher. Syntax assertions also use that full subject
and the current table; syntax properties already decline the snapshot.
Point assertions instead need the live buffer window's point position."
  (let ((i 0) (n (length pat)) hit)
    (while (and (not hit) (< i n))
      (if (and (eq (aref pat i) ?\\) (< (1+ i) n))
          (progn
            (when (eq (aref pat (1+ i)) ?=)
              (setq hit t))
            (setq i (+ i 2)))
        (setq i (1+ i))))
    hit))

(defun nlre--class-table-snapshot ()
  "Snapshot ASCII case images for a cached POSIX upper/lower class."
  (let ((down (make-vector 256 nil))
        (up (make-vector 256 nil))
        (c 0))
    (while (< c 256)
      (aset down c (downcase c))
      (aset up c (upcase c))
      (setq c (1+ c)))
    (vector down up)))

(defun nlre--compile-pattern (pat fold &optional spaces)
  (let* ((nlre--syntax-table nil)
         (nlre--fold fold)
         (nlre--saw-posix-case-class nil)
         (nlre--saw-category-class nil)
         (parsed (nlre--parse-tree pat spaces))
         (nlre--pattern-multibyte (aref parsed 1))
         (source (aref parsed 3))
         (ast (aref parsed 4)) (ng (aref parsed 5))
         (literal (nlre--literal-text ast))
         (literal (and literal (nlre--pattern-kind-text literal)))
         (atom (and (not literal)
                     (let ((node (nlre--single-atom-node ast)))
                       (and node (not (eq (car node) :category)) node))))
         (prefix (and (not literal) (nlre--leading-literal-text
                                     (nlre--seq-nodes ast))))
         (prefix (and prefix (nlre--pattern-kind-text prefix)))
         (plan (cond
             (literal (vector :literal literal fold
                              (nlre--ascii-fold-text literal)
                              (nlre--ascii-text-p literal)))
             (atom (vector :atom atom))
             (t (or (nlre--syntax-run-plan ast)
                    (nlre--setrun-plan ast fold)
                    (nlre--greedy-suffix-plan ast ng fold)
                    (nlre--suffix-plan ast ng fold)))))
            ;; The prefilter's character strings use Unicode, so they cannot
            ;; prove absence of non-ASCII bytes in a unibyte regexp.  Retain
            ;; the ordinary engine (and byte-aware leading prefix) there.
         (pre (and (not literal) (not atom)
                 (or nlre--pattern-multibyte (nlre--ascii-text-p source))
                 (nlre--prefilter ast fold)))
            ;; Unlike the table-independent filter above, these ASCII
            ;; punctuation proofs require the portable default fold.  Keep
            ;; both plans: a cached regexp may see a new table on any call.
         (portable (and fold (not literal) (not atom)
                 (or nlre--pattern-multibyte (nlre--ascii-text-p source))
                 (let ((nlre--translate-table nil))
                   (nlre--prefilter ast :portable)))))
    (vector ast ng plan pre
            (and prefix (vector :literal prefix fold
                                (nlre--ascii-fold-text prefix)
                                (nlre--ascii-text-p prefix)))
            nlre--pattern-multibyte portable
            (and (not plan) (nlre--quick-reject-plan (or portable pre)))
            ;; Slot 8: ASCII first-character map for the generic scan.
            (and (not plan) (nlre--first-map ast fold))
            ;; A snapshot scan cannot preserve live point context.
            ;; In particular, \\= needs a position in the live window,
            ;; not a candidate position in a whole-buffer snapshot.
            ;; Otherwise slot 9 is filled on first use by the scan.
            (and (nlre--starter-context-dependent-p source) 'none)
            ;; GNU retains the case-table image used to compile a cached class.
            (and nlre--saw-posix-case-class (nlre--class-table-snapshot))
            ;; GNU's compiled category first-character map is retained too.
            (and nlre--saw-category-class (copy-category-table (category-table))))))

;; ---- matcher (no closures; rest threaded explicitly) ----

(defvar nlre--caps nil "Vector of (start . end) per group during a match.")

;; Fold only comparison operands; rewriting the regexp would invert \W/\B.

(defun nlre--downcase-char (c)
  "Non-ASCII case fold of C.  A separate function so the hot callers below
keep only allowlisted bytecode opcodes (the inline `downcase' opcode is not
one, which would demote them to the interpreter)."
  (downcase c))

(defun nlre--upcase-char (c)
  "Non-ASCII upcase of C; see `nlre--downcase-char'."
  (upcase c))

(defun nlre--table-char (c table)
  "Read C through TABLE's cached ASCII page or live owner lookup."
  (if (and (< c 256) (aref table 2))
      (aref (aref table 2) c)
    (or (funcall (aref table 1) (aref table 0) c) c)))

(defun nlre--translate-char (c table)
  "Canonicalize C with TABLE, falling back to ordinary case folding."
  (if (and table (not (and (< c 128) (aref table 3))))
      (nlre--table-char c table)
    (if (< c 128)
        (if (and (>= c ?A) (<= c ?Z)) (+ c 32) c)
      (if (fboundp 'nelisp-unicode-canonical-character)
          (nelisp-unicode-canonical-character c)
        (nlre--downcase-char (nlre--upcase-char c))))))

(defun nlre--fold-char (c)
  (if nlre--fold
      (let ((native (and nlre--translate-table (aref nlre--translate-table 5))))
        (if native
            ;; GNU RE_TRANSLATE = char_table_translate (character.h:592).
            (let ((v (aref native c)))
              (if (and (integerp v) (>= v 0)) v c))
          (nlre--translate-char c nlre--translate-table)))
    c))

(defun nlre--character-byte (c)
  "Return C's byte, or nil for a Unicode character without a byte."
  (cond ((< c 128) c)
        ((and (>= c #x3fff80) (<= c #x3fffff)) (- c #x3fff00))))

(defun nlre--literal-char-equal-p (pattern pmulti subject smulti)
  "Compare one literal with GNU's pattern and subject byte-kind rules."
  (if (and (< pattern 128) (< subject 128)
           (or (null nlre--translate-table) (aref nlre--translate-table 3)))
      ;; Byte-kind conversion cannot change ASCII. Avoid the general byte
      ;; translation helpers on the portable path's many failed literals.
      (= (if (and nlre--fold (>= pattern ?A) (<= pattern ?Z)) (+ pattern 32) pattern)
         (if (and nlre--fold (>= subject ?A) (<= subject ?Z)) (+ subject 32) subject))
    (let* ((pc (if pmulti (nlre--fold-char pattern)
               (if (< pattern 128)
                   (or (nlre--character-byte (nlre--fold-char pattern)) pattern)
                 pattern)))
         (sc (if smulti (nlre--fold-char subject)
               (if (< subject 128)
                   (or (nlre--character-byte (nlre--fold-char subject)) subject)
                 subject))))
    (if smulti
        (= sc (if pmulti pc (if (< pc 128) pc (+ #x3fff00 pc))))
      (equal sc (if pmulti (nlre--character-byte pc) pc))))))

(defun nlre--flip-case (c)
  (cond ((and (>= c ?a) (<= c ?z)) (- c 32))
        ((and (>= c ?A) (<= c ?Z)) (+ c 32))
        ((< c 128) c)
        (t (let ((d (nlre--downcase-char c))) (if (eq d c) (nlre--upcase-char c) d)))))

(defun nlre--space-p (c) (or (= c 32) (= c 9) (= c 10) (= c 13) (= c 12)))

(defun nlre--provider-char-syntax (c)
  "The provider's `char-syntax' for a table that is not a char-table.
A separate function: GNU compiles `char-syntax' to opcode 122, which the
standalone VM does not admit, and the predicates below stay byte-code."
  (char-syntax c))

(defvar nlre--setup-syntax-key nil
  "Provider table object that `nlre--setup-syntax-table' last classified.")

(defvar nlre--setup-syntax-gen -1
  "`nlre--syntax-cache-generation' when `nlre--setup-syntax-key' was classified.")

(defvar nlre--setup-syntax-answer nil
  "Answer `nlre--setup-syntax-table' returned for `nlre--setup-syntax-key'.")

(defun nlre--setup-syntax-table ()
  "Read the current syntax table into `nlre--syntax-table' and return it.
The table-or-t classification is reused while the table object and
`nlre--syntax-cache-generation' are unchanged, the same contract as
`nlre--nat-syn-ensure'.  The answer is the table object itself, so in-place
edits (`aset', parent-table changes) stay visible to the predicates."
  (setq nlre--syntax-table
        (if (not (fboundp 'char-syntax))
            'none
          (let ((table (and nlre--syntax-table-reader
                            (funcall nlre--syntax-table-reader))))
            (if (and table (eq table nlre--setup-syntax-key)
                     (= nlre--syntax-cache-generation nlre--setup-syntax-gen))
                nlre--setup-syntax-answer
              (let ((answer (if (if (fboundp 'nelisp--syntax-table-object-p)
                                    (nelisp--syntax-table-object-p table)
                                  (char-table-p table))
                                table
                              t)))
                (setq nlre--setup-syntax-key table
                      nlre--setup-syntax-gen nlre--syntax-cache-generation
                      nlre--setup-syntax-answer answer)
                answer))))))

;; Each predicate reads the class code from the raw descriptor, as GNU's
;; SYNTAX (syntax.h:116-135): an entry that is not a cons is whitespace.
;; `_` is a symbol constituent, not a word constituent.

(defun nlre--word-p (c)
  (let ((table (or nlre--syntax-table (nlre--setup-syntax-table))))
    (if (not (symbolp table))
        (let ((entry (aref table c)))
          (and (consp entry) (= (logand (car entry) 255) 2)))
      (if (eq table t) (eq (nlre--provider-char-syntax c) ?w)
        (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))
            (and (>= c ?0) (<= c ?9)))))))

(defun nlre--symbol-p (c)
  (let ((table (or nlre--syntax-table (nlre--setup-syntax-table))))
    (if (not (symbolp table))
        (let ((entry (aref table c)))
          (and (consp entry) (memq (logand (car entry) 255) '(2 3)) t))
      (if (eq table t) (memq (nlre--provider-char-syntax c) '(?w ?_))
        (or (nlre--word-p c) (= c ?_))))))

;; Unknown syntax classes deliberately match nothing.

(defun nlre--syntax-p (class c)
  (let ((table (or nlre--syntax-table (nlre--setup-syntax-table))))
    (if (not (symbolp table))
        (let ((entry (aref table c)))
          (eq (aref nlre--syntax-designators
                    (if (consp entry) (logand (car entry) 255) 0))
              (if (eq class ?-) 32 class)))
      (if (eq table t) (eq (nlre--provider-char-syntax c) (if (eq class ?-) 32 class))
        (nlre--syntax-p-fallback class c)))))

(defun nlre--syntax-p-fallback (class c)
  "ASCII approximation used only before `char-syntax' exists."
  (cond ((eq class ?w) (nlre--word-p c))
        ((eq class ?_) (= c ?_))
        ((or (eq class ?-) (eq class 32)) (nlre--space-p c))
        ((eq class ?.) (and (> c 32) (< c 127)
                            (not (nlre--word-p c)) (/= c ?_)
                            (not (memq c '(?\( ?\) ?\[ ?\] ?{ ?} ?\" ?\\)))))
        ((eq class ?\() (memq c '(?\( ?\[ ?{)))
        ((eq class ?\)) (memq c '(?\) ?\] ?})))
        ((eq class ?\") (= c ?\"))
        ((eq class ?\\) (= c ?\\))
        (t nil)))

(defun nlre--set-in-ranges (ranges c)
  (let ((hit nil) (rs ranges))
    (while (and rs (not hit))
      (when (and (>= c (car (car rs))) (<= c (cdr (car rs)))) (setq hit t))
      (setq rs (cdr rs)))
    hit))

(defun nlre--posix-class-p (name c)
  "Return non-nil when C belongs to dynamic POSIX class NAME."
  (let ((category (and (>= c 128)
                      (if (fboundp 'get-char-code-property)
                      (get-char-code-property c 'general-category)
                    (and (fboundp 'nelisp-unicode-category)
                         (nelisp-unicode-category c))))))
    (cond
     ((equal name "digit") (and (>= c ?0) (<= c ?9)))
     ((equal name "xdigit")
      (or (and (>= c ?0) (<= c ?9)) (and (>= c ?a) (<= c ?f))
          (and (>= c ?A) (<= c ?F))))
     ((equal name "ascii") (< c 128))
     ((equal name "nonascii") (>= c 128))
     ((equal name "multibyte") (>= c 128))
     ((equal name "unibyte") (< c 128))
     ((equal name "alpha")
      (if (< c 128)
          (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z)))
        (if category (memq category '(Lu Ll Lt Lm Lo Mn Mc Me Nl))
          (/= (nlre--upcase-char c) (nlre--downcase-char c)))))
     ((equal name "alnum")
      (if (< c 128)
          (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))
              (and (>= c ?0) (<= c ?9)))
        (or (and category (memq category '(Lu Ll Lt Lm Lo Mn Mc Me Nl Nd)))
            (and (not category)
                 (or (and (>= c ?0) (<= c ?9))
                     (/= (nlre--upcase-char c) (nlre--downcase-char c)))))))
     ((equal name "word")
      (nlre--word-p c))
     ((equal name "upper")
      (/= c (if (and nlre--compiled-class-table (< c 256))
                (aref (aref nlre--compiled-class-table 0) c)
              (nlre--downcase-char c))))
     ((equal name "lower")
      (let ((down (if (and nlre--compiled-class-table (< c 256))
                      (aref (aref nlre--compiled-class-table 0) c)
                    (nlre--downcase-char c)))
            (up (if (and nlre--compiled-class-table (< c 256))
                    (aref (aref nlre--compiled-class-table 1) c)
                  (nlre--upcase-char c))))
        (and (= c down) (/= c up))))
     ((equal name "space") (nlre--syntax-p 32 c))
     ((equal name "blank")
      (if (< c 128) (memq c '(9 32)) (eq category 'Zs)))
     ((equal name "punct")
      (if (< c 128)
          (and (> c 32) (< c 127)
               (not (or (and (>= c ?a) (<= c ?z))
                        (and (>= c ?A) (<= c ?Z))
                        (and (>= c ?0) (<= c ?9)))))
        (not (nlre--word-p c))))
     ((equal name "cntrl") (< c 32))
     ((equal name "graph")
      (if (< c 256) (and (> c 32) (not (and (>= c 127) (<= c 160))))
        (and category (not (memq category '(Zs Zl Zp Cc Cs Cn))))))
     ((equal name "print")
      (if (< c 256) (and (>= c 32) (not (and (>= c 127) (<= c 159))))
        (and category (not (memq category '(Cc Cs Cn))))))
     (t nil))))

(defun nlre--posix-match-p (name canonical bitmap original)
  "Match GNU's ASCII class bitmap or multibyte predicate."
  (if bitmap
      ;; Class bitmaps contain raw ASCII members plus translated members.
      (or (and (< canonical 128) (nlre--posix-class-p name canonical))
          (and nlre--fold
               (if (and (null nlre--translate-table) (< canonical 128))
                   ;; The only other ASCII preimage under the default fold
                   ;; is an uppercase letter. Custom tables retain the scan.
                   (and (>= canonical ?a) (<= canonical ?z)
                        (nlre--posix-class-p name (- canonical 32)))
                 (let ((ascii 0) found)
                 (while (and (< ascii 128) (not found))
                   (when (and (nlre--posix-class-p name ascii)
                              (= canonical (nlre--fold-char ascii)))
                     (setq found t))
                   (setq ascii (1+ ascii)))
                   found))))
    (if (and nlre--fold (member name '("upper" "lower")))
        (or (nlre--posix-class-p "upper" original)
            (nlre--posix-class-p "lower" original))
      (nlre--posix-class-p name canonical))))

(defun nlre--range-member-match-p (member target bitmap)
  "Test a raw set MEMBER using GNU's translated bitmap/range rules."
  (if (>= member #x3fff80)
      (and bitmap (= member target))
    (let* ((translated (nlre--fold-char member))
           (byte (nlre--character-byte translated)))
      (if bitmap
          (= target (if byte (if (< byte 128) byte (+ #x3fff00 byte))
                      ;; ASCII ranges retain their byte on a nonbyte mapping.
                      (if (< member 128) member -1)))
        (or (and (>= member 128) (= member target))
            (and (>= translated 128) (= translated target)))))))

(defvar nlre--fold-image-cache (make-hash-table :test 'eq :weakness 'key)
  "Private range list -> [live canon, write epoch, translated range image].")

(defun nlre--fold-image-add (image lo hi)
  "Add translated interval LO..HI to IMAGE's bitmap and wide ranges."
  (when (<= lo hi)
    (let ((c (max 0 lo)) (end (min 127 hi)))
      (while (<= c end)
        (aset (aref image 0) c 1)
        (setq c (1+ c))))
    (when (and (<= lo #x3fffff) (>= hi #x3fff80))
      (aset image 1 (cons (cons (max lo #x3fff80) (min hi #x3fffff))
                         (aref image 1))))
    (when (>= hi 128)
      (aset image 2 (cons (cons (max lo 128) hi) (aref image 2))))))

(defun nlre--fold-image-raw (ranges image)
  "Retain GNU's raw wide/byte8 members and translate at most 128 ASCII codes."
  (dolist (range ranges)
    (let ((lo (car range)) (hi (cdr range)))
      (when (and (<= lo #x3fff7f) (>= hi 128))
        (aset image 2 (cons (cons (max lo 128) (min hi #x3fff7f)) (aref image 2))))
      (when (and (<= lo #x3fffff) (>= hi #x3fff80))
        (aset image 1 (cons (cons (max lo #x3fff80) (min hi #x3fffff)) (aref image 1))))
      (let ((c (max 0 lo)) (end (min hi 127)))
        (while (<= c end)
          (let* ((translated (nlre--fold-char c)) (byte (nlre--character-byte translated)))
            ;; GNU retains an ASCII source in the bitmap when its image
            ;; is not a byte; that image also belongs to the wide ranges.
            (if byte (nlre--fold-image-add image translated translated)
              (nlre--fold-image-add image c c)
              (when (>= translated 128)
                (nlre--fold-image-add image translated translated))))
          (setq c (1+ c)))))))

(defun nlre--fold-image-unicode (ranges image)
  "Intersect RANGES with sparse affine intervals of the built-in canon."
  (require 'nelisp-stdlib-unicode)
  (let ((table nelisp--unicode-canonical-ranges) (i 0))
    (while (< i (length table))
      (let ((lo (aref table i)) (hi (aref table (1+ i)))
            (step (aref table (+ i 2))) (delta (aref table (+ i 3))))
        (dolist (range ranges)
          (let ((a (max 128 lo (car range))) (b (min #x3fff7f hi (cdr range))))
            (when (<= a b)
              (if (= step 1)
                  (nlre--fold-image-add image (+ a delta) (+ b delta))
                ;; Only stepped mapping members are visited, never every
                ;; character of an uncased range such as the CJK block.
                (setq a (+ a (mod (- lo a) step)))
                (while (<= a b)
                  (nlre--fold-image-add image (+ a delta) (+ a delta))
                  (setq a (+ a step))))))))
      (setq i (+ i 4)))))

(defvar nlre--fold-image-live-ranges nil)
(defvar nlre--fold-image-live-target nil)

(defun nlre--fold-image-live-entry (key value)
  "Add the constant VALUE image of one live char-table interval KEY.
Named map callback; dynamic owners avoid allocating a capturing closure."
  (when (and (integerp value) (>= value 0))
    (let ((lo (max 128 (if (consp key) (car key) key)))
          (hi (min #x3fff7f (if (consp key) (cdr key) key)))
          (rs nlre--fold-image-live-ranges) found)
      (while (and rs (not found))
        (when (and (<= lo hi) (<= lo (cdar rs)) (<= (caar rs) hi))
          (setq found t))
        (setq rs (cdr rs)))
      (when found
        (nlre--fold-image-add nlre--fold-image-live-target value value)))))

(defun nlre--fold-image (ranges)
  "Return RANGES' image for the current canon, invalidating on live writes.
The built-in Unicode mapping is immutable. Custom owners include the native
char-table write epoch, so a raw canon edit and buffer-local table switches
invalidate even when their canonical table object retains its identity.
GNU reference runs have no native write counter: do not memoize custom owners."
  (let* ((canon (and nlre--translate-table (aref nlre--translate-table 0)))
         (epoch (and canon (nlre--ct-epoch)))
         (cacheable (or (null canon) nlre--ct-epoch-native))
         (memo (and cacheable (gethash ranges nlre--fold-image-cache))))
    (if (and memo (eq canon (aref memo 0)) (eql epoch (aref memo 1)))
        (aref memo 2)
      ;; GNU's translated bitmap/byte8/wide image without a range-sized walk.
      (let ((image (vector (make-vector 128 0) nil nil)))
        (nlre--fold-image-raw ranges image)
        (if (null nlre--translate-table)
            (nlre--fold-image-unicode ranges image)
          ;; Map the current table once under a reentrant, dynamic owner.
          (let ((nlre--fold-image-live-ranges ranges)
                (nlre--fold-image-live-target image))
            (map-char-table #'nlre--fold-image-live-entry
                            (aref nlre--translate-table 0))))
        (when cacheable
          (when (>= (hash-table-count nlre--fold-image-cache) 2048)
            (clrhash nlre--fold-image-cache))
          (puthash ranges (vector canon epoch image) nlre--fold-image-cache))
        image))))

(defun nlre--set-match (neg ranges classes c &optional unibyte ascii-ranges)
  ;; A translated unibyte character that cannot become a byte retains its
  ;; original code, but uses the range table, not the bitmap (GNU execute_charset).
  (let* ((original c)
         (raw (if (and unibyte (>= c 128) (< c 256)) (+ #x3fff00 c) c))
         (translated (nlre--fold-char raw))
         (byte (nlre--character-byte translated))
         (bitmap (and byte t))
         (target (if (and unibyte (not byte)) raw translated))
         (portable (and nlre--fold (null nlre--translate-table)
                        ascii-ranges (< target 128)))
         (hit (and (or portable (not nlre--fold)
                       (and (not bitmap) (>= target 128) (< target #x3fff80)))
                   (nlre--set-in-ranges ranges target)))
         (names classes))
    (while (and names (not hit))
      (setq hit (nlre--posix-match-p (car names) target bitmap original)
            names (cdr names)))
    (when (and portable (not hit) (>= target ?a) (<= target ?z))
      (setq hit (nlre--set-in-ranges ranges (- target 32))))
    (when (and ranges nlre--fold (not portable) (not hit))
      (let ((image (nlre--fold-image ranges)))
        (setq hit (if bitmap
                      (if (< target 128) (= (aref (aref image 0) target) 1)
                        (nlre--set-in-ranges (aref image 1) target))
                    (nlre--set-in-ranges (aref image 2) target)))))
    (if neg (not hit) hit)))

(defvar nlre--category-byte-fastmap nil)

(defun nlre--first-category-seq (nodes)
  "Prefix summary: bit 1 means a reachable category, bit 2 means nullable."
  (let ((mask 2))
    (while (and nodes (/= 0 (logand mask 2)))
      (setq mask (logior (logand mask 1) (nlre--first-category-node (pop nodes)))))
    mask))

(defun nlre--first-category-node (node)
  (let ((tag (car node)))
    (cond
     ((eq tag :category) 1)
     ((eq tag :seq) (nlre--first-category-seq (nth 1 node)))
     ((eq tag :group) (nlre--first-category-node (nth 2 node)))
     ((eq tag :alt)
      (let ((mask 0))
        (dolist (branch (nth 1 node))
          (setq mask (logior mask (nlre--first-category-seq branch))))
        mask))
     ((memq tag '(:star :opt :lazystar :lazyopt :bounded))
      (logior 2 (nlre--first-category-node (nth 1 node))))
     ((memq tag '(:plus :lazyplus)) (nlre--first-category-node (nth 1 node)))
     ((memq tag '(:bos :eos :bol :eol :wordb :wordedge :symedge :backref)) 2)
     (t 0))))

(defun nlre--start-map-seq (nodes c)
  "Return (ALLOWED . NULLABLE) for the candidate byte C in NODES."
  (let (allowed (nullable t))
    (while (and nodes nullable (not allowed))
      (let ((result (nlre--start-map-node (car nodes) c)))
        (setq allowed (car result) nullable (cdr result) nodes (cdr nodes))))
    (cons allowed nullable)))

(defun nlre--start-map-node (node c)
  "Model GNU's first-byte bitmap for a folded unibyte candidate."
  (let ((tag (car node)))
    (cond
     ((eq tag :lit)
      (let* ((raw (nth 1 node))
             (byte (if nlre--pattern-multibyte
                       (nlre--character-byte (nlre--fold-char raw))
                     (if (< raw 128)
                         (or (nlre--character-byte (nlre--fold-char raw)) raw)
                       raw))))
        (cons (and byte (= byte c)) nil)))
     ((eq tag :word)
      (if nlre--category-byte-fastmap (cons t nil)
        (let ((word (nlre--word-p c)))
          (cons (if (nth 1 node) (not word) word) nil))))
     ((eq tag :space)
      (if nlre--category-byte-fastmap (cons t nil)
        (let ((space (nlre--space-p c)))
          (cons (if (nth 1 node) (not space) space) nil))))
     ;; Category membership is looked up in the current buffer at match time.
     ((eq tag :category)
      (cons (or (<= 192 c 248)
                (not (eq (aref (aref (category-table) c) (nth 1 node)) (nth 2 node)))) nil))
     ((eq tag :syntax)
      (if nlre--category-byte-fastmap (cons t nil)
        (let ((syntax (nlre--syntax-p (nth 1 node) c)))
          (cons (if (nth 2 node) (not syntax) syntax) nil))))
     ((eq tag :set)
      (let ((rs (nth 2 node)) (names (nth 3 node)) hit)
        (while (and rs (not hit))
          (let ((member (caar rs)) (end (cdar rs)))
            (while (and (<= member end) (not hit))
              (setq hit (nlre--range-member-match-p member c t)
                    member (1+ member))))
          (setq rs (cdr rs)))
        (while (and names (not hit))
          (setq hit (nlre--posix-match-p (car names) c t c) names (cdr names)))
        (cons (if (nth 1 node) (not hit) hit) nil)))
     ((eq tag :seq) (nlre--start-map-seq (nth 1 node) c))
     ((eq tag :group) (nlre--start-map-node (nth 2 node) c))
     ((eq tag :alt)
      (let ((branches (nth 1 node)) allowed nullable)
        (while (and branches (not allowed))
          (let ((result (nlre--start-map-seq (car branches) c)))
            (setq allowed (car result) nullable (or nullable (cdr result))
                  branches (cdr branches))))
        (cons allowed nullable)))
     ((memq tag '(:star :opt :lazystar :lazyopt :bounded))
      (cons (car (nlre--start-map-node (nth 1 node) c)) t))
     ((memq tag '(:plus :lazyplus)) (nlre--start-map-node (nth 1 node) c))
     ((memq tag '(:bos :eos :bol :eol :wordb :wordedge :symedge)) (cons nil t))
     ;; Unknown consuming nodes conservatively admit a byte.  Their normal
     ;; matcher still decides the result, as for GNU's inaccurate fastmaps.
     (t (cons t (eq tag :backref))))))

(defun nlre--category-candidate-start-p (nodes string pos)
  "Check an initial category against the category map cached with its regexp."
  (let ((node (car nodes))
        (table (or nlre--compiled-category-table (category-table))))
    (when (memq (car node) '(:plus :lazyplus))
      (setq node (nth 1 node)))
    (if (eq (car node) :category)
        (let* ((char (aref string pos))
               (set (char-table-range table char))
               (member (and set (aref set (nth 1 node)))))
          (if (nth 2 node) (not member) member))
      t)))

(defun nlre--candidate-start-p (nodes string pos)
  "Apply category and translated first-character candidate filters."
  (if (and (not nlre--inhibit-search-fastmap)
           nlre--compiled-category-table
           (< pos (length string)))
      (nlre--category-candidate-start-p nodes string pos)
    (if (and (not nlre--inhibit-search-fastmap)
             (< pos (length string))
             (>= (aref string pos) 128)
             (not (multibyte-string-p string))
             (/= 0 (logand (nlre--first-category-seq nodes) 1)))
        (let* ((nlre--category-byte-fastmap t)
               (raw (aref string pos))
               (folded (if nlre--fold
                           (nlre--fold-char (+ #x3fff00 raw))
                         (+ #x3fff00 raw)))
               (byte (or (nlre--character-byte folded) raw))
               (result (nlre--start-map-seq nodes byte)))
          (or (car result) (cdr result)))
      (or (null nlre--translate-table)
          (not nlre--fold)
          nlre--inhibit-search-fastmap
          (>= pos (length string))
          (if (multibyte-string-p string)
              (nlre--category-candidate-start-p nodes string pos)
            (let ((c (aref string pos)))
              (or (>= c 128)
                  (nlre--character-byte (nlre--fold-char c))
                  (let ((result (nlre--start-map-seq nodes c)))
                    (or (car result) (cdr result))))))))))

(defun nlre--match-candidate (nodes string pos n &optional no-byte-category)
  (and (or nlre--inhibit-search-fastmap
           (and (null nlre--translate-table)
                (or no-byte-category
                    (and (null nlre--compiled-category-table)
                         (or (>= pos n) (< (aref string pos) 128)))))
           (nlre--candidate-start-p nodes string pos))
       (nlre--match-list nodes string pos n)))

(defun nlre--anchored-search-reject-p (ast byte)
  "Model GNU's extra fastmap translation after a leading buffer anchor."
  ;; GNU 31.1 regex-emacs.c: re_search_2 sets RANGE=0 after an initial
  ;; begbuf, then its backward fastmap branch translates the raw byte again.
  ;; Capturing groups emit start_memory; shy sequences emit no opcode.
  (let ((nodes (nlre--seq-nodes ast)))
    (while (and nodes (eq (caar nodes) :seq))
      (setq nodes (append (cadar nodes) (cdr nodes))))
    (and (eq (caar nodes) :bos)
         (let ((result (nlre--start-map-seq nodes (nlre--fold-char byte))))
           (not (or (car result) (cdr result)))))))

;; `fboundp' costs a call into the runtime; these never change after load.

(defvar nlre--have-search-chars (fboundp 'nelisp--string-search-chars))

(defvar nlre--have-char-syntax (fboundp 'char-syntax))

(defun nlre--literal-search (needle string start)
  (cond
   (nlre--have-search-chars
    ;; Use the existing character-index scanner directly.  Its t sentinel
    ;; retains the public fallback for representations it cannot handle.
    (let ((result (nelisp--string-search-chars needle string start)))
      (if (eq result t) (string-search needle string start) result)))
   ((and (fboundp 'nelisp--string-search)
         (not (multibyte-string-p needle))
         (not (multibyte-string-p string)))
    (nelisp--string-search needle string start))
   ((fboundp 'string-search) (string-search needle string start))
   (t
    (let ((i start) (n (length string)) (m (length needle)) hit)
      (while (and (not hit) (<= (+ i m) n))
        (if (string= needle (substring string i (+ i m)))
            (setq hit i)
          (setq i (1+ i))))
      hit))))

(defun nlre--folded-text-equal-at-p (text string pos n)
  (let ((i 0) (m (length text)) (ok t))
    (when (> (+ pos m) n) (setq ok nil))
    (while (and ok (< i m))
      (unless (nlre--literal-char-equal-p
               (aref text i) (multibyte-string-p text)
               (aref string (+ pos i)) (multibyte-string-p string))
        (setq ok nil))
      (setq i (1+ i)))
    ok))

(defun nlre--first-char-before (char string from to)
  "Index of the first CHAR in STRING in [FROM, TO), or nil.
A substring of a multibyte string with wide characters costs its start
index, so such a string is read by index, which follows the string's
char/byte cursor; any other string is cut and searched natively."
  (if (and (multibyte-string-p string) (/= (length string) (string-bytes string)))
      (let ((i from) (hit nil))
        (while (and (not hit) (< i to))
          (if (eq (aref string i) char) (setq hit i) (setq i (1+ i))))
        hit)
    (let ((r (nlre--literal-search (char-to-string char) (substring string from to) 0)))
      (and r (+ from r)))))

(defun nlre--literal-plan-match (plan string start n)
  (let ((needle (aref plan 1)) (fold (aref plan 2)))
    (if (not fold) (nlre--literal-search needle string start)
      (let* ((ascii (aref plan 3)) (m (length needle)) (pos start) hit)
        (if (and (null nlre--translate-table)
                 (aref plan 4))
            ;; Standard ASCII folding has exactly the usual upper/lower pair;
            ;; reuse the native literal search instead of scanning each byte.
            (let* ((c (and (> m 0) (aref ascii 0)))
                   (other (and c (nlre--flip-case c))))
              (if (= m 0) start
                ;; P and Q are the next occurrences of the needle's first
                ;; character in each case.  P is kept across candidates and
                ;; searched again only once POS has passed it (:none: there
                ;; is none).  While P exists Q is wanted only before it, so
                ;; that search covers just [POS, P): scanning the rest of
                ;; the subject for the rarer case on every candidate, as
                ;; this once did, made each call cost the subject's length.
                (let ((p nil) (q (if (= c other) :none nil))
                      (cs (char-to-string c)) (os (char-to-string other)))
                  (while (and (not hit) (<= (+ pos m) n))
                    (let (at)
                      (when (and (not (eq p :none)) (or (null p) (< p pos)))
                        (setq p (or (nlre--literal-search cs string pos) :none)))
                      (if (integerp p)
                          (setq at (or (and (not (eq q :none)) (> p pos)
                                            (nlre--first-char-before other string pos p))
                                       p))
                        (when (and (not (eq q :none)) (or (null q) (< q pos)))
                          (setq q (or (nlre--literal-search os string pos) :none)))
                        (setq at (and (integerp q) q)))
                      (if (or (null at) (> (+ at m) n))
                          (setq pos (1+ n))
                        (if (nlre--folded-text-equal-at-p needle string at n)
                            (setq hit at)
                          (setq pos (1+ at)))))))
                hit))
          (while (and (not hit) (<= (+ pos m) n))
            (if (nlre--folded-text-equal-at-p needle string pos n)
                (setq hit pos)
              (setq pos (1+ pos))))
          hit)))))

(defun nlre--suffix-plan-match (plan string start n)
  (let* ((fold (aref plan 2))
         (fast-fold (and fold (aref plan 8)
                         (null nlre--translate-table)))
         (table (if fast-fold (aref plan 6) (aref plan 1)))
         (empty (if fast-fold (aref plan 7) (aref plan 3)))
         xs short hit)
    (if (and fold (not fast-fold))
        (let ((entries (aref plan 5)))
          (while entries
            (let* ((entry (car entries)) (text (car entry)) (variant (cdr entry))
                   (pos (- n (length text))) (bos (aref variant 2)))
              (when (and (>= pos start) (or (null bos) (= (+ pos bos) 0))
                         (or (null hit) (< pos (car hit)))
                         (nlre--folded-text-equal-at-p text string pos n))
                (setq hit (cons pos variant))))
            (setq entries (cdr entries))))
      (when (> n start)
      (let* ((raw-last (aref string (1- n)))
             (raw-last (if (and (not (aref plan 9))
                                (>= raw-last #x3fff80)
                                (<= raw-last #x3fffff))
                           (- raw-last #x3fff00) raw-last))
             (last (if (and fast-fold (< raw-last 128))
                       (if (and (>= raw-last ?A) (<= raw-last ?Z))
                           (+ raw-last 32) raw-last)
                     (if fold (nlre--fold-char raw-last) raw-last))))
        (setq short (gethash last table))
        (when (> (- n start) 1)
          (let* ((raw-prev (aref string (- n 2)))
                 (raw-prev (if (and (not (aref plan 9))
                                    (>= raw-prev #x3fff80)
                                    (<= raw-prev #x3fffff))
                               (- raw-prev #x3fff00) raw-prev))
                 (prev (if (and fast-fold (< raw-prev 128))
                           (if (and (>= raw-prev ?A) (<= raw-prev ?Z))
                               (+ raw-prev 32) raw-prev)
                         (if fold (nlre--fold-char raw-prev) raw-prev))))
            (setq xs (gethash (+ last (* 1114112 (1+ prev)))
                              table))))))
      (while (and (not hit) (or xs short))
        (unless xs (setq xs short short nil))
        (let* ((entry (car xs)) (text (car entry)) (variant (cdr entry))
               (pos (- n (length text))) (bos (aref variant 2)))
          (when (and (>= pos start) (or (null bos) (= (+ pos bos) 0))
                     (if fast-fold
                         (or (eq pos (nlre--literal-search text string pos))
                             (nlre--folded-text-equal-at-p text string pos n))
                       (if fold
                           (nlre--folded-text-equal-at-p text string pos n)
                         (eq pos (nlre--literal-search text string pos)))))
            (setq hit (cons pos variant))))
        (setq xs (cdr xs)))
      (when (and (not hit) empty)
        (let* ((variant (cdr (car empty))) (bos (aref variant 2)))
          (when (or (null bos) (= (+ n bos) 0))
            (setq hit (cons n variant))))))
    hit))

(defun nlre--greedy-suffix-plan-match (plan string start n)
  "Return the rightmost finite suffix match for greedy-dot PLAN."
  (when (= start 0)
    (let ((single (aref plan 5)))
      ;; A single finite suffix needs neither bucket lookup nor candidate
      ;; merging.  Custom canonical tables retain the general path below.
      (if (and (null (cdr single))
               (or (not (aref plan 2)) (null nlre--translate-table)))
          (let* ((entry (car single)) (text (car entry))
                 (pos (- n (length text))))
            (when (and (>= pos 0)
                       (or (eq pos (nlre--literal-search text string pos))
                           (and (aref plan 2)
                                (nlre--folded-text-equal-at-p text string pos n)))
                       (let ((newline (nlre--literal-search "\n" string 0)))
                         (or (null newline) (>= newline pos))))
              (cons pos (cdr entry))))
    (let* ((fold (aref plan 2))
           (fast-fold (and fold (aref plan 8)
                           (null nlre--translate-table)))
           (table (if fast-fold (aref plan 6) (aref plan 1)))
           (empty (if fast-fold (aref plan 7) (aref plan 3)))
           xs short hit
          (newline (if (and nlre--fold nlre--translate-table)
                       (let ((i 0) found)
                         (while (and (< i n) (not found))
                           (when (= (nlre--fold-char (aref string i)) ?\n)
                             (setq found i))
                           (setq i (1+ i)))
                         found)
                     (nlre--literal-search "\n" string 0))))
      (if (and fold (not fast-fold))
          (setq xs (aref plan 5) empty nil)
        (when (> n 0)
        (let* ((raw-last (aref string (1- n)))
               (raw-last (if (and (not (aref plan 9))
                                  (>= raw-last #x3fff80)
                                  (<= raw-last #x3fffff))
                             (- raw-last #x3fff00) raw-last))
               (last (if (and fast-fold (< raw-last 128))
                         (if (and (>= raw-last ?A) (<= raw-last ?Z))
                             (+ raw-last 32) raw-last)
                       (if fold (nlre--fold-char raw-last) raw-last))))
          (setq short (gethash last table))
          (when (> n 1)
            (let* ((raw-prev (aref string (- n 2)))
                   (raw-prev (if (and (not (aref plan 9))
                                      (>= raw-prev #x3fff80)
                                      (<= raw-prev #x3fffff))
                                 (- raw-prev #x3fff00) raw-prev))
                   (prev (if (and fast-fold (< raw-prev 128))
                             (if (and (>= raw-prev ?A) (<= raw-prev ?Z))
                                 (+ raw-prev 32) raw-prev)
                           (if fold (nlre--fold-char raw-prev) raw-prev))))
              (setq xs (gethash (+ last (* 1114112 (1+ prev)))
                                table)))))))
      (setq xs (append xs short empty))
      (while xs
        (let* ((entry (car xs)) (text (car entry)) (variant (cdr entry))
               (pos (- n (length text))))
          (when (and (>= pos 0) (or (null newline) (>= newline pos))
                     (or (null hit) (> pos (car hit)))
                     (if fast-fold
                         (or (eq pos (nlre--literal-search text string pos))
                             (nlre--folded-text-equal-at-p text string pos n))
                       (if fold
                           (nlre--folded-text-equal-at-p text string pos n)
                         (eq pos (nlre--literal-search text string pos)))))
            (setq hit (cons pos variant))))
        (setq xs (cdr xs)))
      hit)))))

;; PLAN is [:atom NODE] (see `nlre--single-atom-node').  `nlre--fold' is
;; already dynamically bound by `nlre-string-match' for the whole call, so
;; `nlre--match-atom1' (via `nlre--fold-char'/`nlre--set-match') sees the
;; right case-fold state without this function re-binding anything.

(defun nlre--atom-plan-match (plan string start n)
  (let ((node (aref plan 1)) (i start) hit)
    (if (and (eq (car node) :set) (null nlre--translate-table))
        ;; The set test alone: `nlre--match-atom1' would add the consumption
        ;; bound check (always true here, I < N = the limit) and a call per
        ;; character to the same `nlre--set-node-match'.
        (let ((unibyte (not (multibyte-string-p string))))
          (while (and (not hit) (< i n))
            (if (nlre--set-node-match node (aref string i) unibyte)
                (setq hit i)
              (setq i (1+ i)))))
      (while (and (not hit) (< i n))
        (if (and (or (null nlre--translate-table)
                     (nlre--candidate-start-p (list node) string i))
                 (nlre--match-atom1 node string i n)) (setq hit i) (setq i (1+ i)))))
    hit))

(defun nlre--plan-set-caps (caps variant start end)
  (aset caps 0 (cons start end))
  (let ((relative (aref variant 1)) (i 1) (n (length caps)))
    (while (< i n)
      (let ((span (aref relative i)))
        (aset caps i
              (and span (cons (+ start (car span)) (+ start (cdr span))))))
      (setq i (1+ i)))))

(defvar nlre--cap-track nil
  "Non-nil while a windowed buffer search runs with a ceiling below its limit.
Then `nlre--cap-refused' records any refusal caused by that ceiling alone.")

(defvar nlre--cap-refused nil
  "Set when the matcher declined a character that exists past the ceiling.")

(defun nlre--can-consume-p (pos n)
  "Return non-nil when a character at POS is within the matcher bounds."
  (if (< pos (if nlre--match-end-limit
                 (min n nlre--match-end-limit)
               n))
      t
    ;; A refusal only the ceiling caused: the real text goes on past it.
    (when (and nlre--cap-track nlre--match-end-limit (< pos n))
      (setq nlre--cap-refused t))
    nil))

(defun nlre--syntax-run-plan-match (plan string start n caps)
  "Match PLAN using live syntax classes and fill CAPS on success.
GNU regex-emacs.c:5175-5200 reads the current syntax class per character
from the table set up for the search; its capture registers at
:4593-4628 retain the final repeated iteration.  The compiled plan
contains only class designators, so direct table edits remain visible even
when they do not invalidate the compiled cache."
  (when (and (= start 0) (>= n (aref plan 3)))
    (let ((classes (aref plan 1)) (end 0)
          (table (or nlre--syntax-table (nlre--setup-syntax-table))))
      (if (symbolp table)
          (while (and (< end n) (memq (nlre--provider-char-syntax (aref string end)) classes))
            (setq end (1+ end)))
        (while (and (< end n)
                    (memq (let ((entry (aref table (aref string end))))
                            (aref nlre--syntax-designators
                                  (if (consp entry) (logand (car entry) 255) 0)))
                          classes))
          (setq end (1+ end))))
      (when (= end n)
        (aset caps 0 (cons 0 n))
        (when (and (aref plan 2) (> n 0))
          (aset caps (aref plan 2) (cons (1- n) n)))
        0))))

(defvar nlre--string-boundary-context nil
  "Non-nil while matching a public string in the Lisp matcher.")

(defvar nlre--boundary-properties nil
  "Whether the current public string match has position-dependent syntax.")

(defvar nlre--syntax-properties-cache (make-hash-table :test 'equal))

(defun nlre--syntax-properties-needed-p (regexp)
  "Whether syntax properties can affect REGEXP or its space substitution."
  (let* ((spaces search-spaces-regexp)
         (entry (gethash regexp nlre--syntax-properties-cache)))
    (unless (and entry (equal spaces (aref entry 1)))
      ;; Both caller-owned strings can change in place. Retain private keys;
      ;; the answer depends on their contents, not on the live syntax table.
      (setq entry
            (vector (copy-sequence regexp)
                    (if (stringp spaces) (copy-sequence spaces) spaces)
                    (or (nlre--pattern-syntax-dependent-p regexp)
                        (and spaces
                             (or (not (stringp spaces))
                                 (nlre--pattern-syntax-dependent-p spaces))))))
      (when (>= (hash-table-count nlre--syntax-properties-cache) 2000)
        (clrhash nlre--syntax-properties-cache))
      (puthash (aref entry 0) entry nlre--syntax-properties-cache))
    (aref entry 2)))

(defun nlre--boundary-properties-p (string)
  "Return non-nil when STRING has live syntax properties for this search."
  (and (boundp 'parse-sexp-lookup-properties)
       parse-sexp-lookup-properties
       ;; The provider's identity table owns string intervals. An absent
       ;; entry proves there is no syntax property to scan.
       (or (not (boundp 'nelisp--tp-string-properties))
           (gethash string nelisp--tp-string-properties))
       (text-property-not-all 0 (length string) 'syntax-table nil string)))

(defun nlre--boundary-constituent-p (s pos char symbol)
  "Whether CHAR at POS in S is a word or, with SYMBOL, a symbol constituent."
  (let ((entry (and nlre--boundary-properties
                    (boundp 'parse-sexp-lookup-properties)
                    parse-sexp-lookup-properties
                    (get-text-property pos 'syntax-table s))))
    (when (and entry (char-table-p entry)) (setq entry (aref entry char)))
    (if (and (consp entry) (integerp (car entry)))
        (let ((code (logand (car entry) 255)))
          (or (= code 2) (and symbol (= code 3))))
      (if symbol (nlre--symbol-p char) (nlre--word-p char)))))

(defun nlre--syntax-at-p (class string pos char)
  "Read a position-dependent syntax CLASS, retaining the table fallback."
  (let ((entry (get-text-property pos 'syntax-table string)))
    (when (and entry (char-table-p entry)) (setq entry (aref entry char)))
    (if (and (consp entry) (integerp (car entry)))
        (let ((code (logand (car entry) 255)))
          (and (< code (length nlre--syntax-designators))
               (eq (aref nlre--syntax-designators code)
                   (if (eq class ?-) 32 class))))
      (nlre--syntax-p class char))))

(defun nlre--boundary-match (tag reverse s pos n)
  "Check one boundary assertion at POS; return POS when it holds."
  (let* ((symbol (eq tag :symedge))
         (left (and (> pos 0) (aref s (1- pos))))
         (right (and (< pos n) (aref s pos)))
         (unibyte (not (multibyte-string-p s)))
         (left (if (and unibyte left (>= left 128)) (+ #x3fff00 left) left))
         (right (if (and unibyte right (>= right 128)) (+ #x3fff00 right) right))
         (before (and left (nlre--boundary-constituent-p s (1- pos) left symbol)))
         (after (and right (nlre--boundary-constituent-p s pos right symbol)))
         ;; GNU only tests script/category separation between word
         ;; constituents when at least one character is not a single byte.
         (split (and (not symbol) before after
                     (or (>= left 256) (>= right 256))
                     (fboundp 'emacs-edit--word-boundary-between-p)
                     (emacs-edit--word-boundary-between-p left right))))
    (and (if (eq tag :wordb)
             (let ((boundary (or (null left) (null right)
                                 (not (eq before after)) split)))
               (if reverse (not boundary) boundary))
           (if reverse (and before (or (not after) split))
             ;; GNU wordbeg/symbeg read the character at POS and fail at the
             ;; search limit, where none is left.
             (and after (or (not before) split)
                  (nlre--can-consume-p pos n))))
         pos)))

(defvar nlre--buffer-point-position nil
  "Live buffer point relative to the current search window; nil for strings.")

(defun nlre--match-atom1 (node s pos n)
  "Match a single non-quantified atom NODE at POS; return end-pos or nil.
Does NOT continue to any rest (used for one repetition)."
  (let ((tag (car node)))
    (cond
     ((eq tag :lit) (and (nlre--can-consume-p pos n)
                         (nlre--literal-char-equal-p
                          (nth 1 node) nlre--pattern-multibyte
                          (aref s pos) (multibyte-string-p s))
                         (1+ pos)))
     ((eq tag :any) (and (nlre--can-consume-p pos n)
                         (not (eq (nlre--fold-char (aref s pos)) ?\n)) (1+ pos)))
     ((eq tag :set) (and (nlre--can-consume-p pos n)
                         (nlre--set-node-match node (aref s pos)
                                              (not (multibyte-string-p s)))
                         (1+ pos)))
     ((eq tag :word)
      (and (nlre--can-consume-p pos n)
           (let ((w (if nlre--boundary-properties
                        (nlre--syntax-at-p ?w s pos (aref s pos))
                      (nlre--word-p (aref s pos)))))
             (if (nth 1 node) (not w) w))
           (1+ pos)))
     ((eq tag :space) (and (nlre--can-consume-p pos n) (let ((w (nlre--space-p (aref s pos)))) (if (nth 1 node) (not w) w)) (1+ pos)))
     ((eq tag :category)
      (and (nlre--can-consume-p pos n)
           (let* ((char (aref s pos))
                  (set (char-category-set
                        (if (and (>= char 128) (not (multibyte-string-p s)))
                            (+ #x3fff00 char)
                          char)))
                  (member (aref set (nth 1 node))))
             (if (nth 2 node) (not member) member))
           (1+ pos)))
     ((eq tag :syntax)
      (and (nlre--can-consume-p pos n)
           (let ((m (if nlre--boundary-properties
                        (nlre--syntax-at-p (nth 1 node) s pos (aref s pos))
                      (nlre--syntax-p (nth 1 node) (aref s pos)))))
             (if (nth 2 node) (not m) m))
           (1+ pos)))
     ((eq tag :wordedge)
      (if nlre--string-boundary-context
          (nlre--boundary-match tag (nth 1 node) s pos n)
        (let ((before (and (> pos 0) (nlre--word-p (aref s (1- pos))) t))
              (after (and (< pos n) (nlre--word-p (aref s pos)) t)))
          (and (if (nth 1 node) (and before (not after))
                 (and after (not before) (nlre--can-consume-p pos n)))
               pos))))
     ((eq tag :symedge)
      (if nlre--string-boundary-context
          (nlre--boundary-match tag (nth 1 node) s pos n)
        (let ((before (and (> pos 0) (nlre--symbol-p (aref s (1- pos))) t))
              (after (and (< pos n) (nlre--symbol-p (aref s pos)) t)))
          (and (if (nth 1 node) (and before (not after))
                 (and after (not before) (nlre--can-consume-p pos n)))
               pos))))
     ((eq tag :wordb)
      (if nlre--string-boundary-context
          (nlre--boundary-match tag (nth 1 node) s pos n)
        (let* ((before (and (> pos 0) (nlre--word-p (aref s (1- pos))) t))
               (after (and (< pos n) (nlre--word-p (aref s pos)) t))
               ;; GNU regex-emacs.c:4972-4974 accepts both string edges,
               ;; even when the adjoining character is not a word constituent.
               (boundary (or (= pos 0) (= pos n) (not (eq before after)))))
          (and (if (nth 1 node) (not boundary) boundary) pos))))
     ((eq tag :backref)
      ;; Matches the text the numbered group last captured (fold-aware);
      ;; an unset group never matches, as in GNU.
      (let ((cap (aref nlre--caps (nth 1 node))))
        (and cap (car cap) (cdr cap)
             (let* ((from (car cap)) (len (- (cdr cap) from)) (end (+ pos len))
                    (lim (if nlre--match-end-limit (min n nlre--match-end-limit) n))
                    (i 0))
               (and (or (<= end lim)
                        (progn
                          ;; The lookahead is one character. A longer
                          ;; backreference may still fit beyond the cap.
                          (when (and nlre--cap-track (< lim n))
                            (setq nlre--cap-refused t))
                          nil))
                    (progn
                      (while (and (< i len)
                                  (let ((a (aref s (+ from i))) (b (aref s (+ pos i))))
                                    (unless (multibyte-string-p s)
                                      (when (>= a 128) (setq a (+ a #x3fff00)))
                                      (when (>= b 128) (setq b (+ b #x3fff00))))
                                    (eq (nlre--fold-char a) (nlre--fold-char b))))
                        (setq i (1+ i)))
                      (= i len))
                    end)))))
     ((eq tag :bol) (and (or (= pos 0) (eq (aref s (1- pos)) ?\n)) pos))
     ((eq tag :eol) (and (or (= pos n) (eq (aref s pos) ?\n)) pos))
     ((eq tag :bos) (and (= pos 0) pos))
     ((eq tag :eos) (and (= pos n) pos))
     ((eq tag :point) (and (eq pos nlre--buffer-point-position) pos))
     (t nil))))

(defun nlre--set-node-match (node c unibyte)
  "Match set NODE using its ASCII plan or its live table-dependent matcher."
  (let ((plan (and (< c 128) (null nlre--translate-table) (nth 5 node))))
    (if plan
        (let* ((byte (if (and nlre--fold (>= c ?A) (<= c ?Z)) (+ c 32) c))
               (hit (= (aref (aref plan (if nlre--fold 1 0)) byte) 1)))
          (if (nth 1 node) (not hit) hit))
      (nlre--set-match (nth 1 node) (nth 2 node) (nth 3 node) c unibyte (nth 4 node)))))

(defun nlre--match-list (nodes s pos n)
  "Match NODES (a seq, possibly containing :star/:group/:alt/sentinels) at POS.
Return end-pos or nil."
  (if (null nodes) pos
    (let* ((nd (car nodes)) (rest (cdr nodes)) (tag (car nd)))
      (cond
       ((eq tag :lit)
        (and (nlre--can-consume-p pos n)
             (nlre--literal-char-equal-p
              (nth 1 nd) nlre--pattern-multibyte
              (aref s pos) (multibyte-string-p s))
             (nlre--match-list rest s (1+ pos) n)))
       ((eq tag :star) (nlre--match-star nd rest s pos n))
       ((eq tag :bounded)
        (or (and (> (nth 2 nd) 0)
                 (nlre--match-list
                  (cons (nth 1 nd)
                        (cons (list :repeat-next pos
                                    (list :bounded (nth 1 nd) (1- (nth 2 nd))))
                              rest)) s pos n))
            (nlre--match-list rest s pos n)))
       ;; Non-greedy: try the REST first, and only consume another repetition
       ;; when that fails -- the mirror image of `nlre--match-star'.
       ((eq tag :lazystar)
        (or (nlre--match-list rest s pos n)
            (nlre--match-list
             (cons (nth 1 nd) (cons (list :repeat-next pos nd) rest)) s pos n)))
       ((eq tag :lazyplus)
        (nlre--match-list
         (cons (nth 1 nd) (cons (list :lazystar (nth 1 nd)) rest)) s pos n))
       ((eq tag :lazyopt)
        (or (nlre--match-list rest s pos n)
            (nlre--match-list (cons (nth 1 nd) rest) s pos n)))
       ((eq tag :plus)
        (nlre--match-list (cons (nth 1 nd) (cons (list :star (nth 1 nd)) rest)) s pos n))
       ((eq tag :opt)
        (or (nlre--match-list (cons (nth 1 nd) rest) s pos n)
            (nlre--match-list rest s pos n)))
       ((eq tag :alt)
        (let ((branches (nth 1 nd)) (res nil))
          (while (and branches (not res))
            (setq res (nlre--match-list (append (car branches) rest) s pos n))
            (setq branches (cdr branches)))
          res))
       ((eq tag :group)
        (nlre--match-list
         (append (list (list :savestart (nth 1 nd)))
                 (nlre--seq-nodes (nth 2 nd))
                 (list (list :saveend (nth 1 nd)))
                 rest)
         s pos n))
       ((eq tag :savestart)
        (let* ((gn (nth 1 nd)) (old (aref nlre--caps gn)))
          (aset nlre--caps gn (cons pos (cdr old)))
          (let ((r (nlre--match-list rest s pos n)))
            (unless r (aset nlre--caps gn old))
            r)))
       ((eq tag :saveend)
        (let* ((gn (nth 1 nd)) (old (aref nlre--caps gn)))
          (aset nlre--caps gn (cons (car old) pos))
          (let ((r (nlre--match-list rest s pos n)))
            (unless r (aset nlre--caps gn old))
            r)))
       ((eq tag :seq)
        (nlre--match-list (append (nth 1 nd) rest) s pos n))
       ((eq tag :repeat-next)
        ;; Keep the repetition's continuation inside its group's search.
        ;; A failed continuation can then revisit an earlier alternative,
        ;; and savestart/saveend unwind captures on that same path.  An
        ;; empty iteration may capture, but cannot start another iteration.
        (nlre--match-list (if (> pos (nth 1 nd)) (cons (nth 2 nd) rest) rest)
                          s pos n))
       (t ;; plain atom
        (let ((p2 (nlre--match-atom1 nd s pos n)))
          (and p2 (nlre--match-list rest s p2 n))))))))

(defun nlre--seq-nodes (node)
  "Return NODE as a list of seq nodes (unwrap :seq / wrap :alt)."
  (cond ((eq (car node) :seq) (nth 1 node))
        (t (list node))))

(defun nlre--backtrack-literal (repeat rest string first end length)
  "Try REST at proven literal positions before END, or return t to decline."
  (let ((head rest) literal)
    (when (and (memq (car repeat) '(:set :word :space :syntax :category))
               (null nlre--translate-table)
               (eq nlre--pattern-multibyte (multibyte-string-p string)))
      (while (memq (caar head) '(:savestart :saveend))
        (setq head (cdr head)))
      (when (eq (caar head) :lit)
        (let ((character (cadar head)))
          (when (or (not nlre--fold) (nlre--nat-caseless-p character))
            (setq literal character)))))
    (if (null literal) t
      (let ((needle (if (multibyte-string-p string) (string literal)
                      (unibyte-string literal)))
            result)
        ;; Search from the end in bounded pieces. A dense run often succeeds
        ;; in the first piece and need never allocate splits for the rest.
        (while (and (> end first) (not result))
          (let* ((start (max first (- end 64)))
                 (text (substring-no-properties string start end))
                 (hit (nlre--literal-search needle text 0)) splits)
            (while hit
              (push (+ start hit) splits)
              (setq hit (nlre--literal-search needle text (1+ hit))))
            (while (and splits (not result))
              (setq result (nlre--match-list rest string (pop splits) length)))
            (setq end start)))
        result))))

(defun nlre--retry-fixed-repeat (x rest s start end n)
  "Try earlier splits of the fixed-width repeat when its first split fails."
  (when (and (> end start)
             (or nlre--boundary-properties (not (nlre--mutually-exclusive-p x rest))))
    (let ((result (if (> end (+ start 16))
                      (nlre--backtrack-literal x rest s start end n)
                    t)))
      (when (eq result t)
        (setq result nil)
        (while (and (not result) (> end start))
          (setq end (1- end)
                result (nlre--match-list rest s end n))))
      result)))

(defun nlre--match-star (node rest s pos n)
  "Match the greedy repeat NODE, then REST."
  (let* ((x (nth 1 node)) (tag (car x)))
    (if (and (not (eq tag :alt))
             (memq tag '(:lit :any :set :word :space :syntax :category)))
        (let ((end pos) next)
          ;; Fixed-width atoms have no captures or internal alternatives.
          ;; Retain every possible split unless the first continuation
          ;; character provably cannot be consumed by the repeated atom.
          (if (eq tag :category)
              ;; Consume the run using the same live category table. Character
              ;; codes are already validated by reading them from the string.
              (let ((table (category-table))
                    (category (nth 1 x))
                    (negated (nth 2 x))
                    (unibyte (not (multibyte-string-p s))))
                (while (and (nlre--can-consume-p end n)
                            (let* ((char (aref s end))
                                   (key (if (and unibyte (>= char 128))
                                            (+ #x3fff00 char)
                                          char)))
                              (not (eq (aref (aref table key) category) negated))))
                  (setq end (1+ end))))
            (while (setq next (nlre--match-atom1 x s end n)) (setq end next)))
          (or (nlre--match-list rest s end n)
              (nlre--retry-fixed-repeat x rest s pos end n)))
      ;; The next repetition can reuse the same AST node.
      (or (nlre--match-list
           (cons x (cons (list :repeat-next pos node) rest)) s pos n)
          (nlre--match-list rest s pos n)))))

(defun nlre--mutually-exclusive-p (x rest)
  "Prove portable atom X disjoint from REST's first required literal.
Groups and capture sentinels consume nothing. Unknown/optional prefixes and
custom canonical tables retain ordinary backtracking. Unicode preimages of
an ASCII literal are tested with the same canonical ASCII set bitmap."
  (when (null nlre--translate-table)
    (let ((todo rest) first done)
      (while (and todo (not done))
        (let ((node (car todo)))
          (cond
           ((memq (car node) '(:savestart :saveend :bos :eos :bol :eol :wordb :wordedge :symedge))
            (setq todo (cdr todo)))
           ((eq (car node) :seq) (setq todo (append (nth 1 node) (cdr todo))))
           ((eq (car node) :group)
            (setq todo (append (nlre--seq-nodes (nth 2 node)) (cdr todo))))
           (t (setq first node done t)))))
      (when (and (eq (car first) :lit) (< (nth 1 first) 128))
        (let* ((c (nth 1 first))
               (c (if (and nlre--fold (>= c ?A) (<= c ?Z)) (+ c 32) c)))
          (cond
           ((and (eq (car x) :set) (nth 5 x))
            (let ((hit (= (aref (aref (nth 5 x) (if nlre--fold 1 0)) c) 1)))
              (if (nth 1 x) hit (not hit))))
           ((and (eq (car x) :lit) (< (nth 1 x) 128))
            (not (nlre--literal-char-equal-p (nth 1 x) t c t)))
           ((eq (car x) :any) (= c 10))
           (t nil)))))))

(defun nlre--match-one (x s pos n)
  "Match exactly one X (atom or group) at POS, no rest; return end or nil."
  (cond
   ((eq (car x) :group)
    (nlre--match-list
     (append (list (list :savestart (nth 1 x)))
             (nlre--seq-nodes (nth 2 x))
             (list (list :saveend (nth 1 x))))
     s pos n))
   ((memq (car x) '(:alt :seq))
    (nlre--match-list (list x) s pos n))
   (t (nlre--match-atom1 x s pos n))))

;; ---- native matcher program (rxnative) ----
;; The matcher core is the native word `nelisp--rx-exec' (scripts/nelisp-
;; standalone-build.el, `m5_rx_*'), a backtracking VM over a program kept in
;; a unibyte string, as GNU keeps a compiled pattern in a buffer
;; (regex-emacs.c, regex_compile / re_match_2_internal).  This is the compiler
;; from the parsed pattern.  Anything it does not model makes it decline
;; (value nil), and the caller then runs the Lisp matcher below instead.
;; Program words are u32, little endian:
;;   [0] total registers  [1] groups  [2] flags (1 anchored at \=`, 2 first-byte
;;   map usable, 4 fold, 8 non-ASCII literal (text must be multibyte), 16 uses
;;   the syntax map, 128 proved ASCII starts except simple fold partners,
;;   256 BOL prefix starts only with ASCII, 512 single negated ASCII class)
;;   [3] entry word  [4] literal probe  [5..36] first map
;;   [37..] code.
;; The probe stores up to three required ASCII bytes (low 24 bits), their
;; count (bits 24..25), and whether they precede absolute EOS (bit 26).
;; Code: 0 MATCH, 1 CHAR c, 2 CHAR2 lc uc, 3 ANY, 4 SET hf m0..m31 (128 bytes),
;; 5 BOL, 6 EOL, 7 BOS, 8 EOS, 9 SAVE r, 10 SPLIT a b (try a, fail to b),
;; 11 JMP a, 12 LOOPSET k, 13 LOOPCHK k a (jump when no progress since
;; LOOPSET), 14 BACKREF g, 15 REP min max ATOM... (greedy single-char loop),
;; 16 WORDBEG \<, 17 WORDEND \>, 18 WORDBOUND \b, 19 NOTWORDBOUND \B, 20 SYMBEG
;; \_<, 21 SYMEND \_> (zero width; GNU wordbeg/wordend/wordbound/notwordbound/
;; symbeg/symend, regex-emacs.c).  They read the syntax class of the two bytes
;; around the position from a 128-entry map held in the capture vector after
;; the 204 capture slots (`nlre--nat-syn-ensure' fills the map before the run).
;; Wide neighbours read the live syntax/script/category tables rooted in
;; slots 465..469. 22 SYNCLS MASK NEG matches one character of a syntax class
;; (\w \W \sC \SC): the class code 0..15
;; (GNU syntax.h order) of the byte is read from a second 128-entry map at caps
;; slots 332..459 (`nlre--nat-cls-fill'), it matches iff bit CODE of MASK
;; differs from NEG; wide codes come from the live syntax table. Header
;; flag 32 marks such a program; the context vector must have 471 slots.
;; An exact non-ASCII literal compiles to CHAR ops of its internal bytes,
;; using a general character-sequence loop for repetition, as GNU matches a
;; multibyte pattern.  23 REQUIRE BYTE WIDTH rejects the current branch if
;; BYTE is absent in the next WIDTH bytes, without consuming text.
;; 24 WIDE-SET m0..m31 (128 bytes) consumes a character outside an ASCII set.
;; It uses normal branch backtracking, whose offsets are character boundaries.
;; 25 DOT-STAR consumes to newline or bound and backtracks by characters.
;; 26 RANGE LO HI NEG matches a character in (or outside) a wide or raw-byte range.
;; 27 HIGH-CLASS CLASS matches [^[:ascii:]] (0) or [[:nonascii:]] (1).
;; 30 CATEGORY MNEMONIC NEG reads the raw character's live category set.
;; 31 CATEGORY-REP MIN MAX MNEMONIC NEG uses one backtrack frame for a run.
;; 32 UNICODE-SET COUNT ASCII-BITMAP RANGE-PAIRS uses sorted inclusive u32 pairs.
;; 33 UNICODE-REP MIN MAX UNICODE-SET... repeats characters with one frame.
;; 34 CHAR C decodes one character; folded programs use the live case table.
;; 35 POSIX-CLASS MASK NEG ASCII-BITMAP reads shared GNU facts/live wide tables.
;; 33 can repeat an embedded 32 or 35, with the same character backtracking.
;; Header bits 16384/32768 request category context / a leading category's
;; live fastmap. Bit 131072 requests a category-dependent prefix union;
;; bit 65536 preserves the category/literal suffix search plan. Captures slots 461..464 root table, ASCII sets, BMP sets
;; and the current canonical case table; their bits are never snapshotted.

(defconst nlre--nat-bitmap-words 32
  "Number of four-byte program words occupied by an ASCII bitmap.")

(defvar nlre--nat-code nil
  "Program words, with an encoded bitmap stored in its first slot.")

(defvar nlre--nat-pc 0)

(defvar nlre--nat-ng 1)

(defvar nlre--nat-nloops 0)

(defvar nlre--nat-fold nil)

(defvar nlre--nat-closed nil)

(defvar nlre--nat-open-groups nil
  "Numbers of the capture groups enclosing the code being generated.")

(defvar nlre--nat-nonascii nil
  "Wide-literal flag, or (WIDE . FIRST-CATEGORY) while compiling categories.
The cons is allocated only for category programs; ordinary compiles use nil/t.")
(defvar nlre--nat-needs-syn nil
  "Table context needed; properties marks actual syntax-property reads.")
(defvar nlre--nat-pattern nil)

(defvar nlre--nat-allow-syn nil
  "Non-nil while compiling for a caller that fills the syntax map first.")

(defvar nlre--nat-allow-cls nil
  "Non-nil while compiling for a caller that also fills the class map.")
(defvar nlre--nat-needs-cls nil
  "Context needed; the symbol properties marks an actual syntax-property read.")
(defvar nlre--nat-syntax-bitmap nil
  "Non-nil when the native program has a syntax-dependent ASCII bitmap.")

(defvar nlre--nat-set-maps nil)

(defconst nlre--nat-inf 4294967295)

(defconst nlre--nat-header 37)

(defconst nlre--nat-max-words 32768)

(defvar nlre--nat-spare-code nil
  "Reusable assembly vector for a native regexp compilation.")

(defvar nlre--nat-decline-reason nil
  "Most recent compiler decline, for the opt-in regexp census.")

(defun nlre--nat-decline (&optional reason)
  (setq nlre--nat-decline-reason (or reason :unsupported-node))
  (throw 'nlre--nat-decline nil))

(defun nlre--nat-emit (&rest words)
  (while words
    (let* ((word (pop words))
           (width (if (stringp word) nlre--nat-bitmap-words 1))
           (next (+ nlre--nat-pc width)))
      (when (> next nlre--nat-max-words) (nlre--nat-decline :program-size))
      (aset nlre--nat-code nlre--nat-pc word)
      (setq nlre--nat-pc next))))

(defun nlre--nat-letter-p (c)
  (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))))

(defun nlre--nat-set-map (node)
  "Return NODE's ASCII membership map for the current compilation."
  (let* ((plan (nth 5 node))
         (slot (and plan (>= (length plan) 6)
                    (+ (if nlre--nat-fold 4 2) (if (nth 1 node) 1 0)))))
    (or (if slot (aref plan slot) (cdr (assq node nlre--nat-set-maps)))
        (let ((map (make-vector 128 0)) (c 0))
          (while (< c 128)
            (when (nlre--set-node-match node c nil) (aset map c 1))
            (setq c (1+ c)))
          (if slot (aset plan slot map)
            (push (cons node map) nlre--nat-set-maps))
          map))))

(defun nlre--nat-set-bytes (node map)
  "Encode MAP as program bytes, caching it for NODE's shared ASCII plan."
  (let* ((plan (nth 5 node))
         (slot (and plan (= (length plan) 10)
                    (+ (if nlre--nat-fold 8 6) (if (nth 1 node) 1 0)))))
    (let ((cached (and slot (aref plan slot))))
      (if (stringp cached) cached
        (let ((span (string-as-unibyte (concat map))))
          (when slot (aset plan slot span))
          span)))))

(defun nlre--nat-set-hf (node _map)
  "Non-zero when a byte >= 128 must make the native matcher decline."
  (let ((hf 0) (ranges (nth 2 node)) (classes (nth 3 node)))
    (when (nth 1 node) (setq hf 1))
    (while ranges
      (when (>= (cdr (car ranges)) 128) (setq hf 1))
      (setq ranges (cdr ranges)))
    (while classes
      (when (member (car classes) '("space" "word"))
        (unless nlre--nat-allow-cls (nlre--nat-decline :class-context))
        (setq nlre--nat-syntax-bitmap t))
      (unless (member (car classes) '("digit" "xdigit" "ascii" "cntrl")) (setq hf 1))
      (setq classes (cdr classes)))
    ;; GNU's built-in canonical table has no wide preimages of ASCII.
    ;; Custom case tables are excluded by the native program's caller.
    hf))

;; Default-fold identities available even before the Unicode table loads.

(defun nlre--nat-caseless-p (c)
  (or (and (>= c #x3041) (<= c #x30ff) (/= c #x30fb) (not (and (>= c #x3099) (<= c #x309c))))
      (and (>= c #x3400) (<= c #x4dbf))
      (and (>= c #x4e00) (<= c #x9fff))
      (and (>= c #xac00) (<= c #xd7a3))
      (and (>= c #x20000) (<= c #x2fa1f))))

(defun nlre--nat-emit-utf8 (c)
  "Emit a case-sensitive literal for Unicode scalar C."
  (when (or (> c #x10ffff) (and (>= c #xd800) (<= c #xdfff)))
    (nlre--nat-decline))
  (if (consp nlre--nat-nonascii)
      (setcar nlre--nat-nonascii t)
    (setq nlre--nat-nonascii t))
  (cond
   ((< c #x800) (nlre--nat-emit 1 (logior #xc0 (/ c 64)) 1 (logior #x80 (logand c 63))))
   ((< c #x10000) (nlre--nat-emit 1 (logior #xe0 (/ c 4096)) 1 (logior #x80 (logand (/ c 64) 63))
                                   1 (logior #x80 (logand c 63))))
   (t (nlre--nat-emit 1 (logior #xf0 (/ c 262144)) 1 (logior #x80 (logand (/ c 4096) 63))
                      1 (logior #x80 (logand (/ c 64) 63)) 1 (logior #x80 (logand c 63))))))

(defconst nlre--nat-empty-bitmap (make-string 128 0)
  "Immutable empty ASCII bitmap for a character-valued literal.")

(defvar nlre--nat-standard-fold nil
  "Non-nil while compiling for searches under the pristine standard case table.
The compiler sets it to `used' when the program depends on that table.")

(defun nlre--nat-emit-char (c)
  "Emit a character literal, including Emacs internal and byte8 characters.
Opcode 34 compares scalar characters and uses the live canon only for
folded programs. Keep the established category/suffix byte-search plan."
  (if (not (multibyte-string-p nlre--nat-pattern))
      (nlre--nat-emit 32 1 nlre--nat-empty-bitmap (+ c #x3fff00) (+ c #x3fff00))
    (if (and (consp nlre--nat-nonascii) (= nlre--nat-ng 1)
             (> (length nlre--nat-pattern) 4)
             (eq (aref nlre--nat-pattern 0) ?\\)
             (memq (aref nlre--nat-pattern 1) '(?c ?C))
             ;; Raw bytes and surrogates have no UTF-8 literal form.
             (<= c #x10ffff) (not (<= #xd800 c #xdfff))
             (nlre--category-suffix-plan nlre--nat-pattern))
        (nlre--nat-emit-utf8 c)
      (if (and nlre--nat-fold nlre--nat-standard-fold
               (not (consp nlre--nat-nonascii))
               (fboundp 'nelisp-unicode-equivalent-character)
               (<= c #x10ffff) (not (<= #xd800 c #xdfff)))
          ;; Under the standard table the case cycle of C is known, so emit
          ;; plain byte literals: the byte scan can skip, unlike opcode 34.
          (let ((other (nelisp-unicode-equivalent-character c)))
            (setq nlre--nat-standard-fold 'used)
            (if (= other c)
                (nlre--nat-emit-utf8 c)
              (let ((branches (list (list (list :lit c)))))
                (while (and (/= other c) (< (length branches) 32))
                  (push (list (list :lit other)) branches)
                  (setq other (nelisp-unicode-equivalent-character other)))
                (unless (= other c) (nlre--nat-decline :program-size))
                (let ((nlre--nat-fold nil))
                  (nlre--nat-node (list :alt branches))))))
        (when nlre--nat-fold
          (unless (consp nlre--nat-nonascii)
            (setq nlre--nat-nonascii (cons nlre--nat-nonascii nil))))
        (nlre--nat-emit 34 c)))))

(defun nlre--nat-wide-set-p (node)
  "Whether NODE excludes only ASCII characters with no wide fold partners."
  ;; The built-in canonical table has no wide preimages of ASCII.
  (and (eq (car node) :set) (nth 1 node) (nth 4 node)
       (not (nth 3 node))))

(defun nlre--nat-high-class (node)
  "Return the native operand for a set containing only a non-ASCII class."
  (when (and (eq (car node) :set) (null (nth 2 node)))
    (cond ((and (nth 1 node) (equal (nth 3 node) '("ascii"))) 0)
          ((and (not (nth 1 node)) (equal (nth 3 node) '("nonascii"))) 1))))

(defun nlre--nat-unicode-set-p (node)
  "Whether NODE needs character membership rather than an ASCII bitmap."
  (and (eq (car node) :set)
       (or (nth 1 node)
           (let ((names (nth 3 node)) (ranges (nth 2 node)) (widep nil))
             (while (and names (not widep))
               (unless (member (car names) '("digit" "xdigit" "ascii" "cntrl"))
                 (setq widep t))
               (setq names (cdr names)))
             (while (and ranges (not widep))
               (when (>= (cdr (car ranges)) 128) (setq widep t))
               (setq ranges (cdr ranges)))
             widep))))

(defvar nlre--nat-case-owner nil)
(require 'nelisp-regexp-native-layout)

(defmacro nlre--nat-publish-syntax (table)
  "Root TABLE already read by cache validation, without changing ASCII-map keys."
  ;; The sole writer below creates the private owner at the declared size.
  `(when nlre--nat-case-owner
     (aset nlre--nat-case-owner (nelisp-nk-table-owner-layout payload-slot) ,table)))

(defun nlre--nat-case-owner-ensure ()
  "Put the live case owner into the capture vector, once per process.
A baked image calls this, so that no search has to come here first."
  (when (< (length nlre--nat-caps) nelisp-rx-capture-length)
    (setq nlre--nat-caps (vconcat nlre--nat-caps (make-vector (- nelisp-rx-capture-length (length nlre--nat-caps)) -1))))
  (nlre--nat-unspill)
  (aset nlre--nat-caps nelisp-rx-context-case-owner-slot
        (if (and (vectorp nlre--nat-case-owner)
                 (= (length nlre--nat-case-owner) nelisp-rx-case-owner-length))
            nlre--nat-case-owner
            (setq nlre--nat-case-owner
                  (vector (standard-case-table)
                          (and (boundp 'nelisp-casetab--buffer-tables) nelisp-casetab--buffer-tables)
                          (and (boundp 'nelisp-casetab--buffer-tables) 'nelisp--current-buffer)
                          nil)))))

(defun nlre--nat-posix-set (node &optional words-only)
  "Emit a SET4 bitmap with a deferred wide POSIX mask, or return its WORDS-ONLY."
  (let ((mask 0))
    (dolist (name (nth 3 node))
      ;; Native POSIX class words consult the live case owner at execution,
      ;; while GNU caches these class bitmaps with the compiled pattern.
      ;; For custom tables, decline so the cached Lisp class image is used.
      (when (and (member name '("upper" "lower"))
                 (nlre--read-translate-table))
        (nlre--nat-decline))
      (setq mask (logior mask (or (cdr (assoc name nelisp-nk-class-bits)) 0))))
    ;; Syntax properties affect only the syntax predicates. Case-only
    ;; classes need live case roots, but must not request a syntax proof.
    (when (/= 0 (logand mask nelisp-nk-class-syntax-mask))
      (unless nlre--nat-allow-cls (nlre--nat-decline))
      (unless nlre--nat-needs-cls (setq nlre--nat-needs-cls 'table))
      (setq nlre--nat-syntax-bitmap t))
    (when (/= 0 (logand mask (logior nelisp-nk-class-syntax-mask nelisp-nk-class-case-mask)))
      ;; Only a wide character needs the live case owner. Keep POSIX sets
      ;; out of the per-search category setup, including on ASCII subjects.
      (unless nlre--nat-needs-cls (setq nlre--nat-needs-cls 'table))
      (nlre--nat-case-owner-ensure))
    (prog1 (let ((words (list 4 (logior nelisp-rx-posix-bitmap-flag mask
                                       (if (nth 1 node) nelisp-rx-posix-negate-flag 0))
                              (nlre--nat-set-bytes node (nlre--nat-set-map node)))))
             (if words-only words (apply #'nlre--nat-emit words)))
      (when (/= 0 (logand mask nelisp-nk-class-syntax-mask))
        (nlre--nat-publish-syntax (nlre--nat-syntax-key))))))

(defun nlre--nat-ascii-ranges-p (node)
  "NODE has no explicit wide range; named classes may still be wide."
  (let ((ranges (nth 2 node)))
    (while (and ranges (< (cdr (car ranges)) 128))
      (setq ranges (cdr ranges)))
    (not ranges)))

(defun nlre--nat-unicode-set (node)
  "Emit sorted disjoint character ranges (opcode 32).
Partition at GNU Unicode, case, syntax and explicit range boundaries. This
work is done once per compiled pattern, never on entry to the native VM."
  (if (nlre--nat-ascii-ranges-p node)
      (nlre--nat-posix-set node)
  ;; Plain/syntax-only program caches deliberately skip syntax validation.
  ;; Keep dependent bitmaps in the class cache, as ASCII SET already does.
  (when (or (member "word" (nth 3 node)) (member "space" (nth 3 node))
            (member "punct" (nth 3 node)))
    (unless nlre--nat-allow-cls (nlre--nat-decline)))
      (require 'nelisp-stdlib-unicode)
  (let ((bounds (list 0 128 256 1114112 4194176 4194304)) (i 0) (runs nil))
    (dolist (r (nth 2 node))
      (push (car r) bounds) (push (1+ (cdr r)) bounds))
    (if (null (nth 3 node))
        ;; An explicit set changes membership only at a range endpoint or
        ;; at a member's canonical image or preimage.
        (when nlre--nat-fold
          (setq bounds (nconc (nelisp-unicode-canonical-range-bounds (nth 2 node)) bounds)))
    (dolist (table (list nelisp--unicode-category-ranges nelisp--unicode-syntax-ranges))
      (setq i 0)
      (while (< i (length table))
        (push (aref table i) bounds) (push (1+ (aref table (1+ i))) bounds)
        (setq i (+ i 3))))
    ;; A stepped case range can alternate upper/lower on every character.
    (dolist (table (list nelisp--unicode-simple-upcase-ranges
                         nelisp--unicode-simple-downcase-ranges
                         nelisp--unicode-canonical-ranges))
      (setq i 0)
      (while (< i (length table))
        (let ((c (aref table i)) (end (aref table (1+ i))))
          (while (<= c end) (push c bounds) (push (1+ c) bounds) (setq c (1+ c))))
        (setq i (+ i 4)))))
    (when (or (member "word" (nth 3 node)) (member "space" (nth 3 node))
              (member "punct" (nth 3 node)))
      (setq nlre--nat-syntax-bitmap t)
      (let ((table (nlre--setup-syntax-table)))
        (unless (symbolp table)
          (map-char-table (lambda (key _value)
                            (push (if (consp key) (car key) key) bounds)
                            (push (1+ (if (consp key) (cdr key) key)) bounds)) table))))
    (setq bounds (sort (delete-dups bounds) #'<))
    (while (cdr bounds)
      (let ((lo (car bounds)) (hi (1- (cadr bounds))))
        (when (and (<= 0 lo hi 4194303) (nlre--set-node-match node lo nil))
          (if (and runs (= lo (1+ (cdar runs)))) (setcdr (car runs) hi)
            (push (cons lo hi) runs))))
      (setq bounds (cdr bounds)))
    (setq runs (nreverse runs))
    (nlre--nat-emit 32 (length runs)
                    (nlre--nat-set-bytes node (nlre--nat-set-map node)))
    (dolist (r runs) (nlre--nat-emit (car r) (cdr r))))))

(defvar nlre--nat-wide-groups nil
  "Closed group ASTs, inspected only when a folded backreference needs them.")
(defun nlre--nat-capture-wide-p (node)
  "Whether NODE can consume a non-ASCII character in the built-in fold."
  (let ((tag (car node)))
    (cond
     ((eq tag :lit) (not (< (nth 1 node) 128)))
     ((memq tag '(:any :word :syntax :category)) t)
     ((eq tag :set) (nlre--nat-unicode-set-p node))
     ((eq tag :backref)
      (let ((target (cdr (assq (nth 1 node) nlre--nat-wide-groups))))
        (and target (nlre--nat-capture-wide-p target))))
     ((eq tag :group) (nlre--nat-capture-wide-p (nth 2 node)))
     ((memq tag '(:seq :alt))
      (let ((children (nth 1 node)) (wide nil))
        (while (and children (not wide))
          (setq wide (nlre--nat-capture-wide-p
                      (if (eq tag :alt) (list :seq (car children)) (car children))))
          (setq children (cdr children)))
        wide))
     ((memq tag '(:star :plus :opt :lazystar :lazyplus :lazyopt :bounded))
      (nlre--nat-capture-wide-p (nth 1 node))))))
(defvar nlre--nat-finite-wide-enable t
  "Enable finite scalar alternatives; nil only for a native size-budget retry.")

(defun nlre--nat-finite-wide-set (node)
  "Return scalar alternatives for a small positive set of wide characters.
Keep the byte bitmap for ASCII sets.  Under folding, require every wide
character to be invariant in the default case-equivalence table."
  (when (and nlre--nat-finite-wide-enable
             (eq (car node) :set) (not (nth 1 node)) (not (nth 3 node)))
    (let ((ranges (nth 2 node)) (wide nil) (valid t) (branches nil) (count 0))
      (while (and ranges valid)
        (let* ((range (pop ranges)) (lo (car range)) (hi (cdr range)))
          (if (or (/= lo hi) (< lo 0) (> hi #x10ffff) (>= count 32))
              (setq valid nil)
            (when (>= lo 128)
              (setq wide t)
              (when (and nlre--nat-fold
                         (not (and (fboundp 'nelisp-unicode-equivalent-character)
                                   (= lo (nelisp-unicode-equivalent-character lo)))))
                (setq valid nil)))
            (push (list (list (if (>= lo 128) :scalar :lit) lo)) branches)
            (setq count (1+ count)))))
      (and valid wide (nreverse branches)))))

(defun nlre--nat-atom-words (node)
  "Return the program words of single-character NODE, or nil."
  (let ((tag (car node)))
    (cond
     ((eq tag :lit)
      (let ((c (nth 1 node)))
        (when (or (not (integerp c)) (< c 0)) (nlre--nat-decline))
        ;; Wide literals need the character sequence emitted by nat-node.
        ;; A byte-repeat would quantify only their leading UTF-8 byte.
        (when (< c 128)
          (if (and nlre--nat-fold (nlre--nat-letter-p c))
              (list 2 (if (<= c ?Z) (+ c 32) c) (if (>= c ?a) (- c 32) c))
            (list 1 c)))))
     ((eq tag :category)
      (unless (or nlre--nat-allow-syn nlre--nat-allow-cls) (nlre--nat-decline :category-context))
      (unless (consp nlre--nat-nonascii)
        (setq nlre--nat-nonascii (cons nlre--nat-nonascii nil)))
      (list 30 (nth 1 node) (if (nth 2 node) 1 0)))
     ((and (eq tag :set) (nlre--nat-unicode-set-p node)
           (not (nlre--nat-wide-set-p node)) (not (nlre--nat-wide-range node))
           (null (nlre--nat-high-class node)) (nlre--nat-ascii-ranges-p node))
      (nlre--nat-posix-set node t))
     ;; A positive ASCII-only range has neither wide members nor table
     ;; predicates. Its shared plan already contains the default fold.
     ((and (eq tag :set) (nth 4 node) (not (nth 1 node)) (null (nth 3 node)))
      (let ((map (nlre--nat-set-map node)))
        (list 4 0 (nlre--nat-set-bytes node map))))
     ((and (eq tag :set) (not (nlre--nat-unicode-set-p node))
           (not (nlre--nat-wide-set-p node))
           (not (nlre--nat-wide-range node))
           (null (nlre--nat-high-class node)))
      (when (and (not nlre--nat-allow-cls)
                 (or (member "space" (nth 3 node)) (member "word" (nth 3 node))))
        (nlre--nat-decline))
      (let ((map (nlre--nat-set-map node)))
        (list 4 (nlre--nat-set-hf node map) (nlre--nat-set-bytes node map))))
     (t nil))))

(defun nlre--nat-new-loop ()
  (prog1 (+ (* 2 nlre--nat-ng) nlre--nat-nloops)
    (setq nlre--nat-nloops (1+ nlre--nat-nloops))))

(defun nlre--nat-repeat (words min max)
  "Emit the single-character opcode WORDS repeated greedily MIN..MAX times."
  (if (= (car words) 30)
      (apply #'nlre--nat-emit 31 min max (cdr words))
    (apply #'nlre--nat-emit 15 min max words)))

(defun nlre--nat-star (x lazy)
  "Emit the loop of X (a star), greedy or LAZY, with GNU's empty-iteration stop."
  (let* ((l1 nlre--nat-pc) (k (nlre--nat-new-loop)) exit-a exit-b)
    (nlre--nat-emit 10 0 0)
    (if lazy
        (progn (aset nlre--nat-code (+ l1 2) (+ l1 3)) (setq exit-a (+ l1 1)))
      (aset nlre--nat-code (+ l1 1) (+ l1 3)) (setq exit-a (+ l1 2)))
    (nlre--nat-emit 12 k)
    (nlre--nat-node x)
    (nlre--nat-emit 13 k 0)
    (setq exit-b (1- nlre--nat-pc))
    (nlre--nat-emit 11 l1)
    (aset nlre--nat-code exit-a nlre--nat-pc)
    (aset nlre--nat-code exit-b nlre--nat-pc)))

(defun nlre--nat-opt (x lazy)
  (let ((l1 nlre--nat-pc))
    (nlre--nat-emit 10 0 0)
    (if lazy
        (aset nlre--nat-code (+ l1 2) (+ l1 3))
      (aset nlre--nat-code (+ l1 1) (+ l1 3)))
    (nlre--nat-node x)
    (aset nlre--nat-code (if lazy (+ l1 1) (+ l1 2)) nlre--nat-pc)))

(defun nlre--nat-bounded (x extra)
  "Emit X? nested EXTRA deep, an empty iteration ending the chain.
Above 16 levels a counted loop (opcodes 36 and 37) replaces the copies."
  (if (> extra 16)
      (nlre--nat-counted-optional x extra)
  (let ((k (nlre--nat-new-loop)) (fixups nil) (i 0))
    (while (< i extra)
      (let ((l nlre--nat-pc))
        (nlre--nat-emit 10 (+ l 3) 0)
        (setq fixups (cons (+ l 2) fixups))
        (nlre--nat-emit 12 k)
        (nlre--nat-node x)
        (when (< (1+ i) extra)
          (nlre--nat-emit 13 k 0)
          (setq fixups (cons (1- nlre--nat-pc) fixups))))
      (setq i (1+ i)))
    (dolist (f fixups) (aset nlre--nat-code f nlre--nat-pc)))))

(defun nlre--nat-counted-optional (x extra)
  "Emit X up to EXTRA times as a counted greedy loop."
  (let ((k (nlre--nat-new-loop)) (c (nlre--nat-new-loop)) top exit-a exit-b)
    (nlre--nat-emit 36 c)
    (setq top nlre--nat-pc)
    (nlre--nat-emit 37 c extra 0)
    (setq exit-a (1- nlre--nat-pc))
    (nlre--nat-emit 12 k)
    (nlre--nat-node x)
    (nlre--nat-emit 13 k 0)
    (setq exit-b (1- nlre--nat-pc))
    (nlre--nat-emit 11 top)
    (aset nlre--nat-code exit-a nlre--nat-pc)
    (aset nlre--nat-code exit-b nlre--nat-pc)))

(defun nlre--nat-counted-mandatory (x count)
  "Emit X exactly COUNT times as a counted loop."
  (let ((c (nlre--nat-new-loop)) top)
    (nlre--nat-emit 36 c)
    (setq top nlre--nat-pc)
    (nlre--nat-node x)
    (nlre--nat-emit 38 c count top)))

;; Mask of the class codes a class atom accepts (bit K = code K).  The Lisp
;; matcher compares the designator of a code with the class character
;; (`nlre--syntax-p'; ?- stands for the space designator); \w is code 2.

(defun nlre--nat-cls-mask (node)
  (if (eq (car node) :word) 4
    (let ((c (nth 1 node)) (k 0) (m 0) (bit 1))
      (unless (integerp c) (nlre--nat-decline))
      (when (eq c ?-) (setq c 32))
      (while (< k 16)
        (when (eq (aref nlre--syntax-designators k) c) (setq m (+ m bit)))
        (setq k (1+ k) bit (* bit 2)))
      m)))

(defconst nlre--nat-wide-dot-map
  (let ((map (make-vector 128 1)))
    (aset map ?\n 0)
    (string-as-unibyte (concat map))))

(defun nlre--nat-wide-range (node)
  "Return a raw-byte range the VM can compare without case translation.
Unicode ranges use character SETs, including on unibyte ASCII subjects."
  (when (and (eq (car node) :set) (null (nth 3 node)))
    (let* ((ranges (nth 2 node)) (range (car ranges)))
      (when (and range (null (cdr ranges))
                 (<= #x3fff80 (car range) (cdr range) #x3fffff))
        range))))

(defun nlre--nat-node (node)
  (let ((tag (car node)))
    (cond
     ((eq tag :lit)
      (let ((c (nth 1 node)))
        (cond
         ((or (not (integerp c)) (< c 0)) (nlre--nat-decline))
         ((>= c 128) (nlre--nat-emit-char c))
         (t
          (let* ((fold (and nlre--nat-fold (nlre--nat-letter-p c)))
                 (pc nlre--nat-pc)
                 (next (+ pc (if fold 3 2))))
            (when (> next nlre--nat-max-words) (nlre--nat-decline :program-size))
            (if fold
                (let ((lower (logior c 32)))
                  (aset nlre--nat-code pc 2)
                  (aset nlre--nat-code (1+ pc) lower)
                  (aset nlre--nat-code (+ pc 2) (- lower 32)))
              (aset nlre--nat-code pc 1)
              (aset nlre--nat-code (1+ pc) c))
            (setq nlre--nat-pc next))))))
     ((eq tag :set)
      (let ((range (nlre--nat-wide-range node))
            (high-class (nlre--nat-high-class node)))
        (cond
         ((and (not (nth 4 node)) (nlre--nat-finite-wide-set node))
          (nlre--nat-node (list :alt (nlre--nat-finite-wide-set node))))
         (high-class (nlre--nat-emit 27 high-class))
         (range
          ;; Byte8 ranges also decode unibyte subjects.
          (let ((raw-byte (>= (car range) #x3fff80)))
            (unless raw-byte
              (if (consp nlre--nat-nonascii)
                  (setcar nlre--nat-nonascii t)
                (setq nlre--nat-nonascii t)))
            (nlre--nat-emit (if raw-byte 28 26)
                            (car range) (cdr range) (if (nth 1 node) 1 0))))
         ((nlre--nat-wide-set-p node)
          (nlre--nat-emit 24 (nlre--nat-set-bytes node (nlre--nat-set-map node))))
         ((nlre--nat-unicode-set-p node) (nlre--nat-unicode-set node))
         (t (apply #'nlre--nat-emit (nlre--nat-atom-words node))))))
     ((eq tag :any)
      (nlre--nat-emit 24 nlre--nat-wide-dot-map))
     ((memq tag '(:word :syntax))
      (unless (and nlre--nat-allow-syn nlre--nat-allow-cls) (nlre--nat-decline :class-context))
      (setq nlre--nat-needs-cls 'properties)
      (nlre--nat-emit 22 (nlre--nat-cls-mask node)
                      (if (nth (if (eq tag :word) 1 2) node) 1 0)))
     ((eq tag :category)
      (unless (or nlre--nat-allow-syn nlre--nat-allow-cls) (nlre--nat-decline :category-context))
      (unless (consp nlre--nat-nonascii)
        (setq nlre--nat-nonascii (cons nlre--nat-nonascii nil)))
      (nlre--nat-emit 30 (nth 1 node) (if (nth 2 node) 1 0)))
     ((eq tag :wordedge) (unless nlre--nat-allow-syn (nlre--nat-decline :syntax-context)) (setq nlre--nat-needs-syn 'properties) (nlre--nat-emit (if (nth 1 node) 17 16)))
     ((eq tag :wordb) (unless nlre--nat-allow-syn (nlre--nat-decline :syntax-context)) (setq nlre--nat-needs-syn 'properties) (nlre--nat-emit (if (nth 1 node) 19 18)))
     ((eq tag :symedge) (unless nlre--nat-allow-syn (nlre--nat-decline :syntax-context)) (setq nlre--nat-needs-syn 'properties) (nlre--nat-emit (if (nth 1 node) 21 20)))
     ((eq tag :bol) (nlre--nat-emit 5))
     ((eq tag :eol) (nlre--nat-emit 6))
     ((eq tag :bos) (nlre--nat-emit 7))
     ((eq tag :eos) (nlre--nat-emit 8))
     ((eq tag :seq) (nlre--nat-nodes (nth 1 node)))
     ((eq tag :alt)
      (let ((branches (nth 1 node)) (jumps nil))
        (while branches
          (if (cdr branches)
              (let ((l nlre--nat-pc))
                (nlre--nat-emit 10 (+ l 3) 0)
                (nlre--nat-nodes (car branches))
                (nlre--nat-emit 11 0)
                (setq jumps (cons (1- nlre--nat-pc) jumps))
                (aset nlre--nat-code (+ l 2) nlre--nat-pc))
            (nlre--nat-nodes (car branches)))
          (setq branches (cdr branches)))
        (dolist (j jumps) (aset nlre--nat-code j nlre--nat-pc))))
     ((eq tag :group)
      (let ((g (nth 1 node)))
        (when (or (< g 1) (>= g nlre--nat-ng)) (nlre--nat-decline))
        (nlre--nat-emit 9 (* 2 g))
        (let ((nlre--nat-open-groups (cons g nlre--nat-open-groups)))
          (nlre--nat-node (nth 2 node)))
        (nlre--nat-emit 9 (1+ (* 2 g)))
        (when nlre--nat-fold
          (push (cons g (nth 2 node)) nlre--nat-wide-groups))
        (setq nlre--nat-closed (cons g nlre--nat-closed))))
     ((eq tag :backref)
      ;; GNU rejects a back reference to a group that is still open.
      (when (memq (nth 1 node) nlre--nat-open-groups)
        (signal 'invalid-regexp '("Invalid back reference")))
      (when (and nlre--nat-fold (nlre--nat-capture-wide-p node))
        (unless (consp nlre--nat-nonascii)
          (setq nlre--nat-nonascii (cons nlre--nat-nonascii nil))))
      (nlre--nat-emit 14 (nth 1 node)))
     ;; A singleton complement of newline has the same character set as dot.
     ((and (eq tag :star)
           (let ((atom (nth 1 node)))
             (or (eq (car atom) :any)
                 (and (eq (car atom) :set) (nth 1 atom)
                      (null (nth 3 atom)) (equal (nth 2 atom) '((10 . 10)))))))
      (nlre--nat-emit 25))
     ((and (memq tag '(:star :plus)) (nlre--nat-unicode-set-p (nth 1 node))
           (not (nlre--nat-ascii-ranges-p (nth 1 node)))
           (not (nlre--nat-finite-wide-set (nth 1 node)))
           (not (nlre--nat-wide-set-p (nth 1 node)))
           (not (nlre--nat-wide-range (nth 1 node)))
           (null (nlre--nat-high-class (nth 1 node))))
      ;; Greedy character repeat over one shared range payload. ASCII uses
      ;; its bitmap; wide characters use the GNU-derived disjoint ranges.
      (nlre--nat-emit 33 (if (eq tag :star) 0 1) nlre--nat-inf)
      (nlre--nat-unicode-set (nth 1 node)))
     ((eq tag :star)
      (let* ((atom (nth 1 node)) (words (nlre--nat-atom-words atom)))
        (if words
            (nlre--nat-repeat words 0 nlre--nat-inf)
          (nlre--nat-star atom nil))))
     ((eq tag :plus)
      (let* ((atom (nth 1 node)) (words (nlre--nat-atom-words atom)))
        (if words
            (nlre--nat-repeat words 1 nlre--nat-inf)
          (nlre--nat-node atom)
          (nlre--nat-star atom nil))))
     ((eq tag :opt)
      (let* ((atom (nth 1 node)) (words (nlre--nat-atom-words atom)))
        (if words
            (nlre--nat-repeat words 0 1)
          (nlre--nat-opt atom nil))))
     ((eq tag :lazystar) (nlre--nat-star (nth 1 node) t))
     ((eq tag :lazyplus)
      (nlre--nat-node (nth 1 node))
      (nlre--nat-star (nth 1 node) t))
     ((eq tag :lazyopt) (nlre--nat-opt (nth 1 node) t))
     ((eq tag :bounded)
      (let* ((atom (nth 1 node))
             ;; Preserve compact byte-repeat compilation above the generic
             ;; expansion limit. Its wide-input decline remains counted; do
             ;; not turn a formerly compilable interval into a compiler miss.
             (words (if (and (> (nth 2 node) 16) (eq (car atom) :set)
                             (not (nth 4 atom)) (nlre--nat-finite-wide-set atom))
                        (let ((map (nlre--nat-set-map atom)))
                          (list 4 (nlre--nat-set-hf atom map)
                                (nlre--nat-set-bytes atom map)))
                      (nlre--nat-atom-words atom))))
        (if words
            (nlre--nat-repeat words 0 (nth 2 node))
          (nlre--nat-bounded atom (nth 2 node)))))
     ;; The raw-aware decoder compares Unicode scalars too. Unlike emitted
     ;; UTF-8 byte literals it is safe on unibyte subjects: byte8 characters
     ;; cannot accidentally match a Unicode scalar, even as UTF-8 byte runs.
     ((eq tag :scalar)
      (nlre--nat-emit 28 (nth 1 node) (nth 1 node) 0))
     (t (nlre--nat-decline)))))

(defun nlre--prefix-byte-width (node fold)
  "Return an upper byte bound for the short literal NODE, or nil."
  (let ((tag (car node)))
    (cond
     ((eq tag :lit)
      (let ((c (nth 1 node)))
        (and (< c 128)
             (if (and fold (memq c '(?k ?K ?s ?S))) 3 1))))
     ((eq tag :seq)
      (let ((children (nth 1 node)) (width 0))
        (while (and children width)
          (let ((part (nlre--prefix-byte-width (pop children) fold)))
            (setq width (and part (+ width part)))))
        width))
     ((eq tag :alt)
      (let ((branches (nth 1 node)) (width 0))
        (while (and branches width)
          (let ((part (nlre--prefix-byte-width (list :seq (pop branches)) fold)))
            (setq width (and part (max width part)))))
        width))
     ((eq tag :group) (nlre--prefix-byte-width (nth 2 node) fold))
     ((memq tag '(:opt :lazyopt)) (nlre--prefix-byte-width (nth 1 node) fold)))))

(defun nlre--bounded-inner-literal (nodes fold)
  "Return (BYTE . WIDTH) when NODES require BYTE within a bounded prefix."
  (let ((width 0) result)
    (while (and width (< width 24) nodes (not result))
      (let* ((node (pop nodes))
             (tag (car node))
             (c (nth 1 node)))
        (cond
         ((eq tag :seq) (setq nodes (append c nodes)))
         ((eq tag :group) (push (nth 2 node) nodes))
         ((and (eq tag :lit) (> width 0) (<= 33 c) (< c 127)
               (not (nlre--nat-letter-p c)))
          (setq result (cons c (1+ width))))
         (t (let ((part (nlre--prefix-byte-width node fold)))
              (setq width (and part (+ width part))))))))
    result))

(defun nlre--nat-nodes (nodes)
  (while nodes
    ;; A stable inner literal can disqualify a branch before a word
    ;; assertion would defer to the multibyte matcher. The original
    ;; assertion and capture instructions still run on a possible match.
    (when (memq (caar nodes) '(:wordedge :symedge))
      (let ((literal (nlre--bounded-inner-literal (cdr nodes) nlre--nat-fold)))
        (when literal (nlre--nat-emit 23 (car literal) (cdr literal)))))
    (let ((node (pop nodes)) (count 1))
      ;; The parser repeats one node object for an interval's lower bound.
      (while (eq (car nodes) node)
        (setq count (1+ count) nodes (cdr nodes)))
      (cond
       ((> count 16) (nlre--nat-counted-mandatory node count))
       (t (while (> count 0)
            (nlre--nat-node node)
            (setq count (1- count))))))))

(defun nlre--nat-ascii-start-atom-p (node)
  "Whether NODE consumes one character and can start only with ASCII."
  (cond
   ((eq (car node) :lit)
    (let ((c (nth 1 node)))
      (and (< c 128) (or (not nlre--nat-fold) (not (memq c '(?k ?K ?s ?S)))))))
   ((and (eq (car node) :set) (not (nth 1 node)) (nth 4 node) (not (nth 3 node)))
    (or (not nlre--nat-fold)
        (let ((map (nlre--nat-set-map node)))
          (and (= 0 (aref map ?k)) (= 0 (aref map ?s))))))))

(defun nlre--nat-bol-ascii-start-p (nodes)
  "Prove that a simple BOL prefix can scan only ASCII starts."
  (when (eq (caar nodes) :bol)
    (pop nodes)
    (while (and (memq (caar nodes) '(:star :opt :lazystar :lazyopt :bounded))
                (nlre--nat-ascii-start-atom-p (nth 1 (car nodes))))
      (pop nodes))
    (let ((first (car nodes)))
      (nlre--nat-ascii-start-atom-p
       (if (memq (car first) '(:plus :lazyplus)) (nth 1 first) first)))))

(defun nlre--nat-first-atom (node fm)
  (let ((tag (car node)) (c 0))
    (cond
     ((eq tag :lit)
      (let ((ch (nth 1 node)))
        (aset fm ch 1)
        (when (and nlre--nat-fold (nlre--nat-letter-p ch))
          (aset fm (if (<= ch ?Z) (+ ch 32) (- ch 32)) 1))))
     ((eq tag :any)
      (while (< c 128) (unless (= c 10) (aset fm c 1)) (setq c (1+ c))))
     (t
      (let ((m (nlre--nat-set-map node)))
        (while (< c 128) (when (= 1 (aref m c)) (aset fm c 1)) (setq c (1+ c))))))))

(defun nlre--nat-first-wide-fold (c fm)
  "Add the ASCII starts of a folded wide literal C to FM.
Under the standard case table only the ASCII members of C's case cycle
\(for example KELVIN SIGN and k) can start a match.  Any other table needs
every ASCII start, because its canon may map C to an ASCII character."
  (if (and nlre--nat-standard-fold
           (fboundp 'nelisp-unicode-equivalent-character))
      (let ((other (nelisp-unicode-equivalent-character c)) (steps 0))
        (setq nlre--nat-standard-fold 'used)
        (while (and (/= other c) (< steps 32))
          (when (< other 128)
            (aset fm other 1)
            (when (nlre--nat-letter-p other)
              (aset fm (if (<= other ?Z) (+ other 32) (- other 32)) 1)))
          (setq other (nelisp-unicode-equivalent-character other)
                steps (1+ steps)))
        (when (>= steps 32) (fillarray fm 1)))
    (fillarray fm 1)))

(defun nlre--nat-first-node (node fm)
  "Add the possible first characters of NODE to FM; non-nil when NODE can be empty."
  (let ((tag (car node)))
    (cond
     ;; High start bytes are scanned separately. A wide folded literal can
     ;; also match ASCII, so retain all ASCII candidates in that case.
     ((and (eq tag :lit) (integerp (nth 1 node)) (>= (nth 1 node) 128))
      (when nlre--nat-fold (nlre--nat-first-wide-fold (nth 1 node) fm))
      nil)
     ((memq tag '(:lit :any :set)) (nlre--nat-first-atom node fm) nil)
     ;; A class atom consumes one character whose class depends on the table:
     ;; every ASCII start byte is possible.
     ((eq tag :category)
      (setcdr nlre--nat-nonascii t)
      (fillarray fm 1) nil)
     ((memq tag '(:word :syntax))
      (let ((c 0)) (while (< c 128) (aset fm c 1) (setq c (1+ c)))) nil)
     ((memq tag '(:bol :eol :bos :eos :wordb :wordedge :symedge)) t)
     ((eq tag :seq) (nlre--nat-first-seq (nth 1 node) fm))
     ((eq tag :alt)
      (let ((n nil))
        (dolist (b (nth 1 node)) (when (nlre--nat-first-seq b fm) (setq n t)))
        n))
     ((eq tag :group) (nlre--nat-first-node (nth 2 node) fm))
     ((memq tag '(:star :opt :lazystar :lazyopt :bounded))
      (nlre--nat-first-node (nth 1 node) fm) t)
     ((memq tag '(:plus :lazyplus)) (nlre--nat-first-node (nth 1 node) fm))
     ((eq tag :backref) (let ((c 0)) (while (< c 128) (aset fm c 1) (setq c (1+ c)))) t)
     (t (nlre--nat-decline)))))

(defun nlre--nat-first-seq (nodes fm)
  (let ((nullable t))
    (while (and nodes nullable)
      (setq nullable (nlre--nat-first-node (car nodes) fm) nodes (cdr nodes)))
    nullable))

(defun nlre--nat-words-string (words)
  "Encode WORDS as little-endian u32s in the matcher's unibyte program."
  (let ((program (make-string (* 4 (length words)) 0))
        (index 0))
    (dolist (word words)
      ;; Opcodes and ASCII operands fit in one byte. The output's initial
      ;; zeros already represent their high bytes and unused fastmap words.
      (if (< word 256)
          (unless (= word 0) (aset program index word))
        (aset program index (logand word 255))
        (aset program (+ index 1) (logand (/ word 256) 255))
        (when (>= word 65536)
          (aset program (+ index 2) (logand (/ word 65536) 255))
          (when (>= word 16777216)
            (aset program (+ index 3) (/ word 16777216)))))
      (setq index (+ index 4)))
    program))

(defun nlre--nat-literal-probe (nodes fold)
  "Pack a required literal prefix or an absolute-end suffix of NODES."
  (let* ((tail (reverse nodes))
         (suffix (eq (caar tail) :eos))
         (run (cond (suffix (cdr tail))
                    ((memq (caar nodes) '(:bos :bol)) (cdr nodes))
                    (t nodes)))
         (bytes 0) (count 0) (shift 1))
    (while (and (< count 3) (eq (caar run) :lit)
                (< (nth 1 (car run)) 128))
      (let ((c (nth 1 (car run))))
        (when (and fold (<= ?A c) (<= c ?Z)) (setq c (+ c 32)))
        (setq bytes (if suffix (+ bytes (* c shift)) (+ (* 256 bytes) c))
              count (1+ count) shift (* shift 256) run (cdr run))))
    ;; The existing first-byte map already checks a one-byte prefix.
    (if (or (> count 1) (and suffix (> count 0)))
        (+ bytes (* count 16777216) (if suffix 67108864 0))
      0)))

(defconst nlre--nat-literal-pieces
  (let ((exact (make-vector 128 nil)) (folded (make-vector 128 nil)))
    (dotimes (c 128)
      (let ((literal (unibyte-string 1 0 0 0 c 0 0 0)))
        (aset exact c literal)
        (aset folded c
              (if (nlre--nat-letter-p c)
                  (let ((lower (logior c 32)))
                    (unibyte-string 2 0 0 0 lower 0 0 0 (- lower 32) 0 0 0))
                literal))))
    (vector exact folded))
  "Immutable native VM instructions for plain ASCII literal characters.")

(defun nlre--nat-literal-program (pattern fold)
  "Emit the native program for a nonempty, plain ASCII PATTERN."
  (let* ((length (length pattern))
         (prefix (make-string (* 4 nlre--nat-header) 0))
         (pieces (aref nlre--nat-literal-pieces (if fold 1 0)))
         (instructions (list "\0\0\0\0"))
         (index length))
    (while (> index 0)
      (setq index (1- index)
            instructions (cons (aref pieces (aref pattern index)) instructions)))
    (aset prefix 0 2)
    (aset prefix 4 1)
    (aset prefix 8 (if fold 6 2))
    ;; Flag 1024 enables first-byte word skipping in forward buffer scans.
    (aset prefix 9 4)
    (aset prefix 12 nlre--nat-header)
    (let ((first (car instructions)))
      (aset prefix (+ 20 (aref first 4)) 1)
      (when (= (aref first 0) 2)
        (aset prefix (+ 20 (aref first 8)) 1)))
    (when (> length 1)
      (let ((probe-length (min length 3)) (remaining instructions))
        (aset prefix 19 probe-length)
        (while (> probe-length 0)
          (setq probe-length (1- probe-length))
          (aset prefix (+ 16 probe-length) (aref (car remaining) 4))
          (setq remaining (cdr remaining)))))
    (apply #'concat prefix instructions)))

(defvar nlre--nat-point-mode nil
  "While compiling a program for `\\=': `empty' or `fail' replaces each \\=.")

(defun nlre--point-subst (x mode)
  "Copy tree X, replacing each (:point) node as MODE says.
`empty' is a zero-width match; `fail' can never match (end of text, then a
character)."
  (cond
   ((not (consp x)) x)
   ((eq (car x) :point)
    (if (eq mode 'empty) (list :seq nil) (list :seq (list (list :eos) (list :lit ?a)))))
   (t (nlre--point-subst-list x mode))))

(defun nlre--point-subst-list (x mode)
  (cons (nlre--point-subst (car x) mode)
        (let ((tail (cdr x)))
          (if (consp tail) (nlre--point-subst-list tail mode) tail))))

(defun nlre--point-has-p (x)
  (and (consp x)
       (or (eq (car x) :point)
           (let ((found nil))
             (while (and (consp x) (not found))
               (setq found (nlre--point-has-p (car x)) x (cdr x)))
             found))))

(defun nlre--point-check (node zero)
  "Check that every \\= in NODE is reached with nothing consumed.
ZERO is true while nothing has been consumed since the match start.  Return
(OK . ZERO-AFTER)."
  (let ((tag (car node)))
    (cond
     ((eq tag :point) (if zero (cons t t) (list nil)))
     ((memq tag '(:bos :eos :bol :eol :wordb :wordedge :symedge)) (cons t zero))
     ((eq tag :seq) (nlre--point-check-list (nth 1 node) zero))
     ((eq tag :alt)
      (let ((branches (nth 1 node)) (ok t) (after t))
        (while (and branches ok)
          (let ((r (nlre--point-check-list (pop branches) zero)))
            (setq ok (car r) after (and after (cdr r)))))
        (if ok (cons t after) (list nil))))
     ((eq tag :group) (nlre--point-check (nth 2 node) zero))
     ((nlre--point-has-p node) (list nil))
     (t (cons t nil)))))

(defun nlre--point-check-list (nodes zero)
  (let ((ok t))
    (while (and nodes ok)
      (let ((r (nlre--point-check (pop nodes) zero)))
        (setq ok (car r) zero (cdr r))))
    (if ok (cons t zero) (list nil))))

(defvar nlre--nat-point-ok (make-hash-table :test 'equal)
  "Regexp -> t when every \\= sits at the match start, else :no.")

(defvar nlre--nat-point-tables (make-vector 12 nil)
  "Program caches for \\= regexps, by mode, capability and case folding.")

(defun nlre--nat-point-ok-p (regexp)
  "True when REGEXP can run natively as a pair of \\=-free programs.
GNU's \\= holds at the live point, which no cached program may keep.  When
every \\= is reached before any text is consumed, it can only hold where the
match starts at point.  The program with \\= empty then answers the match
that starts at point and the program with \\= failing answers the others."
  (let ((cached (gethash regexp nlre--nat-point-ok)))
    (unless cached
      (let ((parsed (nlre--parse-tree regexp nil)))
        (setq cached (if (car (nlre--point-check (aref parsed 4) t)) t :no))
        (when (>= (hash-table-count nlre--nat-point-ok) 500)
          (clrhash nlre--nat-point-ok))
        (puthash (copy-sequence regexp) cached nlre--nat-point-ok)))
    (eq cached t)))

(defun nlre--nat-point-entry (regexp fold mode kind)
  "Cached (PROGRAM . GROUPS) of REGEXP with \\= as MODE.
KIND 0 allows class programs, 1 syntax assertions only, 2 every anchored opcode."
  (let* ((index (+ (if (eq mode 'fail) 6 0) (* 2 kind) (if fold 1 0)))
         (table (or (aref nlre--nat-point-tables index)
                    (aset nlre--nat-point-tables index (make-hash-table :test 'equal))))
         (nlre--nat-point-mode mode))
    (cond ((= kind 0) (nlre--nat-cache-entry regexp table fold nil t t))
          ((= kind 1) (nlre--nat-cache-entry regexp table fold nil t nil))
          (t (nlre--nat-cache-entry regexp table fold nil t 'any)))))

(defun nlre--nat-point-programs (regexp fold)
  "Return (AT-POINT . ELSEWHERE) entries for a \\= REGEXP, or nil."
  (and (nlre--nat-point-ok-p regexp)
       (let ((a (or (nlre--nat-point-entry regexp fold 'empty 0)
                    (nlre--nat-point-entry regexp fold 'empty 1)))
             (b (or (nlre--nat-point-entry regexp fold 'fail 0)
                    (nlre--nat-point-entry regexp fold 'fail 1))))
         (and a b (= (cdr a) (cdr b)) (cons a b)))))

(defun nlre--nat-compile (pat fold)
  "Return the native program string for regexp PAT under FOLD, or nil."
  (let ((n (length pat)))
    (cond
     ((= n 0) nil)
     ((and (null search-spaces-regexp) (null nlre--nat-canon-eqv)
           (<= n (/ (- nlre--nat-max-words nlre--nat-header 1) 3))
           (nlre--sm-plain-p pat 0))
      (nlre--nat-literal-program pat fold))
     (t
      (or
       (catch 'nlre--nat-decline
	(let* ((nlre--fold fold) (nlre--translate-table nil)
               (nlre--saw-category-class nil)
               (parsed (nlre--parse-tree pat search-spaces-regexp))
               (ast (let ((tree (if nlre--nat-point-mode
                                    (nlre--point-subst (aref parsed 4) nlre--nat-point-mode)
                                  (aref parsed 4))))
                      (if nlre--nat-canon-eqv (nlre--nat-canon-ast tree) tree)))
               (nlre--nat-ng (aref parsed 5))
               (nlre--nat-code
                (prog1 (or nlre--nat-spare-code
                           (make-vector nlre--nat-max-words 0))
                  (setq nlre--nat-spare-code nil)))
               (nlre--nat-pc nlre--nat-header)
               (nlre--nat-nloops 0)
               (nlre--nat-fold fold)
               (nlre--nat-closed nil)
               (nlre--nat-open-groups nil)
               (nlre--nat-wide-groups nil)
               (nlre--nat-nonascii nil)
               (nlre--nat-needs-syn nil)
               (nlre--nat-needs-cls nil)
               (nlre--nat-syntax-bitmap nil)
               (nlre--syntax-table nil)
               (nlre--nat-set-maps nil)
               (nlre--nat-pattern pat)
               (fm (make-string 128 0))
               (top (nlre--seq-nodes ast))
               (flags (if fold 4 0)))
          (when nlre--saw-category-class (nlre--nat-decline :category-cache))
          (when (> nlre--nat-ng 230) (nlre--nat-decline :capture-count))
          (nlre--nat-node ast)
          (nlre--nat-emit 0)
          ;; This program is exactly one negated ASCII class and ACCEPT.
          (when (and (= nlre--nat-pc (+ nlre--nat-header 3))
                     (= (aref nlre--nat-code nlre--nat-header) 27)
                     (= (aref nlre--nat-code (1+ nlre--nat-header)) 0))
            (setq flags (logior flags 512)))
          (unless (nlre--nat-first-node ast fm)
            (setq flags (logior flags 2))
            ;; A broad first map cannot skip high bytes. Reuse the portable
            ;; starter proof for programs with word/symbol assertions, which
            ;; would otherwise decline on unrelated multibyte characters.
            (when (and nlre--nat-needs-syn
                       (nlre--first-map-fill ast (make-vector 128 0) fold t))
              (setq flags (logior flags 128))))
          (when (and (/= 0 (logand flags 2)) (nlre--nat-bol-ascii-start-p top))
            (setq flags (logior flags 256)))
          ;; Category state piggybacks on the existing wide-literal binding.
          ;; ASCII compiles pay only the inline type test, with no extra
          ;; dynamic bindings or scratch-vector accesses.
          (when (consp nlre--nat-nonascii)
            ;; The dynamic prefix walk handles category fastmap unions,
            ;; including captures, alternation and nullable quantifiers.
            (when (cdr nlre--nat-nonascii)
              (setq flags (logior flags 131072)))
            (setq flags (logior flags 16384))
            (when (or (eq (caar top) :category)
                      (and (eq (caar top) :plus)
                           (eq (car (nth 1 (car top))) :category)))
              (setq flags (logior flags 32768)))
            ;; Preserve the existing category/literal suffix search plan in
            ;; the VM. Retrying a greedy category run at every character would
            ;; turn long Japanese prose into quadratic work.
            (when (and (= nlre--nat-ng 1) (> n 4) (multibyte-string-p pat)
                       (eq (aref pat 0) ?\\) (memq (aref pat 1) '(?c ?C))
                       (nlre--category-suffix-plan pat))
              (setq flags (logior flags 65536)))
            (setq nlre--nat-nonascii (car nlre--nat-nonascii)))
          (when nlre--nat-nonascii (setq flags (logior flags 8)))
          (when nlre--nat-needs-syn (setq flags (logior flags 16)))
          (when nlre--nat-needs-cls (setq flags (logior flags 32)))
          ;; POSIX sets read the syntax table, but GNU ignores syntax-table
          ;; text properties for them. Only assertions and SYNCLS read those.
          (unless (or (eq nlre--nat-needs-syn 'properties)
                      (eq nlre--nat-needs-cls 'properties))
            (setq flags (logior flags nelisp-rx-property-free-flag)))
          (when nlre--nat-syntax-bitmap (setq flags (logior flags 64)))
          (when (eq (car-safe (car top)) :bos) (setq flags (logior flags 1)))
          (let ((header (nlre--nat-words-string
                         (list (+ (* 2 nlre--nat-ng) nlre--nat-nloops)
                               nlre--nat-ng flags nlre--nat-header
                               (nlre--nat-literal-probe top fold))))
                (words nil) (spans nil) (j nlre--nat-header))
            (while (< j nlre--nat-pc)
              (let ((word (aref nlre--nat-code j)))
                (if (stringp word)
                    (progn
                      (when words
                        (push (nlre--nat-words-string (nreverse words)) spans)
                        (setq words nil))
                      (push word spans)
                      (aset nlre--nat-code j nil)
                      (setq j (+ j nlre--nat-bitmap-words)))
                  (push word words)
                  (setq j (1+ j)))))
            (when words (push (nlre--nat-words-string (nreverse words)) spans))
            ;; A declined compilation can leave objects in the vector.
            ;; Only reuse it after successfully serializing and clearing it.
            (prog1 (apply #'concat header fm (nreverse spans))
              (setq nlre--nat-spare-code nlre--nat-code)))))
       ;; Scalar alternatives must not reduce the set of compilable programs.
       ;; If expansion exhausts the budget, retry the existing compact native
       ;; bitmap representation. This is a native compilation retry, not a
       ;; route to the portable matcher; it can happen only once.
       (and nlre--nat-finite-wide-enable
            (eq nlre--nat-decline-reason :program-size)
            (let ((nlre--nat-finite-wide-enable nil))
              (nlre--nat-compile pat fold))))))))


;; ---- native matcher: cache and entry points ----

(defvar nlre--nat-have (fboundp 'nelisp--rx-exec)
  "Non-nil when the native matcher word is linked into this image.")

(defvar nlre--nat-progs (make-hash-table :test 'equal)
  "Case-sensitive regexp cache.  See `nlre--nat-cache-entry'.")

(defvar nlre--nat-progs-fold (make-hash-table :test 'equal)
  "Like `nlre--nat-progs' for case-folding searches.")

(defvar nlre--nat-lits (make-hash-table :test 'equal)
  "Case-sensitive literal search cache.  See `nlre--nat-cache-entry'.")

(defvar nlre--nat-lits-fold (make-hash-table :test 'equal)
  "Like `nlre--nat-lits' for case-folding searches.")

(defvar nlre--nat-lits-fold-std (make-hash-table :test 'equal)
  "Folded multibyte literal programs valid only for the standard case table.")

(defvar nlre--nat-sprogs-fold-std (make-hash-table :test 'equal)
  "Folded multibyte buffer regexp programs valid only for the standard case table.")

(defvar nlre--nat-scratch nil
  "Preallocated registers, undo log and backtrack frames of `nelisp--rx-exec'.")
(unless (boundp 'nelisp-rx-context-length)
  (require 'nelisp-regexp-native-layout))
(defun nlre--nat-unspill ()
  "Restore the context which the registers of a match of many groups covered."
  (when (and (>= (length nlre--nat-caps) nelisp-rx-capture-length)
             (eq (aref nlre--nat-caps (1- nelisp-rx-capture-length)) 1))
    (let ((i nelisp-rx-context-map-slot))
      (while (< i nelisp-rx-context-length)
        (aset nlre--nat-caps i
              (aref nlre--nat-caps (+ nelisp-rx-context-spill-slot
                                      (- i nelisp-rx-context-map-slot))))
        (setq i (1+ i))))
    (aset nlre--nat-caps (1- nelisp-rx-capture-length) -1)))
(defvar nlre--nat-caps (make-vector nelisp-rx-capture-length -1)
  "Capture positions written by `nelisp--rx-exec' (two per group, 204 slots),
then the 128-entry syntax map read by the word and symbol assertions (204..331)
and the 128-entry class-code map read by SYNCLS (332..459).  An image whose
vector is shorter (a defvar does not resize it) never runs class programs.
Slot 460 is the transient buffer hint; 461..464 root live category context.
Slots 465..469 root live Unicode syntax, script and word-boundary context;
slot 470 roots the live case-table owner descriptor.")
(defvar nlre--nat-script-data nil)
;; The cold prelude can match before emacs-edit-builtins declares these.
;; Declare GNU's special variables here so dynamic bindings remain visible.
(defvar word-combining-categories '((nil . ?^) (?^) (?C . ?H) (?C . ?K)))
(defvar word-separating-categories '((?H . ?K)))
(defun nlre--nat-context-fill ()
  "Root the live owners once; wide native boundaries read their current values.
The ordinary ASCII path needs no buffer/list identity checks or setter wrapper."
  (aset nlre--nat-caps nelisp-rx-context-categories-slot
        (if (boundp 'nelisp--category-buffer-tables)
            (vector (standard-category-table) nelisp--category-buffer-tables
                    'nelisp--current-buffer)
          ;; The reference twin resolves GNU's opaque buffer-local table.
          (vector (category-table) nil nil)))
  (aset nlre--nat-caps nelisp-rx-context-combining-slot 'word-combining-categories)
  (aset nlre--nat-caps nelisp-rx-context-separating-slot 'word-separating-categories))

(defvar nlre--nat-syn-key nil
  "The syntax table `nlre--nat-caps' slots 204..331 were filled from.")

(defvar nlre--nat-syn-gen -1
  "`nlre--syntax-cache-generation' when the syntax map was filled.")

(defvar nlre--nat-seen nil
  "(BUFFER . TICK) for the last buffer search without usable text.")

(defun nlre--nat-seen-killed-buffer ()
  "Release the last-buffer memo when its buffer is killed."
  (when (and nlre--nat-seen
             (eq (car nlre--nat-seen) (current-buffer)))
    (setq nlre--nat-seen nil))
  (nlre--nat-narrow-release))

(add-hook 'kill-buffer-hook #'nlre--nat-seen-killed-buffer)

(defvar nlre--nat-last nil
  "Most recently used native program cache entry, shared across search callers.")

(defvar nlre--nat-last-search nil
  "The entry `nlre--nat-program-syn' returned last.
`looking-at' replaces `nlre--nat-last' with an entry of its own table, so a
loop that searches and then checks the match needs both.")

(defvar nlre--nat-string-last nil
  "The last case-sensitive string regexp snapshot and its compiled answer.")

(defvar nlre--nat-string-last-fold nil
  "The last folded string regexp snapshot and its compiled answer.")

(defvar nlre--entry-string-ring (make-vector 3073 nil)
  "Compiled string regexp rows of the native `string-match' entry.
Slot 0 holds a regexp the entry asks Lisp to compile.  Slots 1 to 2048 are
two-way sets indexed by the regexp object, the rest is indexed by content.")

(defvar nlre--entry-buffer-ring (make-vector 3073 nil)
  "Compiled buffer search rows, laid out as `nlre--entry-string-ring'.")

(defun nlre--nat-syntax-key ()
  (and nlre--syntax-table-reader (funcall nlre--syntax-table-reader)))


(defun nlre--nat-cache-valid-p (entry)
  ;; Bitmap identity and its live wide owner must come from the same read.
  (or (= (length entry) 3)
      (and (= (aref entry 3) nlre--syntax-cache-generation)
           (eq (aref entry 4) (nlre--nat-syntax-key))
           (progn
             (nlre--nat-publish-syntax (aref entry 4))
             t))))

(defun nlre--nat-wide-literal-program (pattern)
  "Compile a short exact wide PATTERN for the native byte scanner."
  (when (and (multibyte-string-p pattern)
             (<= 1 (length pattern) 128)
             (> (string-bytes pattern) (length pattern)))
    (let ((index 0)
          (size (length pattern)))
      ;; Raw byte characters require the representation-sensitive matcher.
      (while (and (< index size) (<= (aref pattern index) #x10ffff))
        (setq index (1+ index)))
      (when (= index size)
        (let* ((bytes (string-as-unibyte pattern))
               (header (make-string (* 4 (1+ nlre--nat-header)) 0)))
          (aset header 4 1)
          ;; 4096 = raw exact literal; 8 = requires a multibyte subject.
          (aset header 8 8)
          (aset header 9 16)
          (aset header 12 nlre--nat-header)
          ;; Reserve an opcode word so the window-width check declines.
          (aset header (* 4 nlre--nat-header) 29)
          (concat header bytes))))))

(defun nlre--nat-cache-entry (re table fold literal syntax classes
                                 &optional known-miss any-case-table)
  "Return the native cache entry for RE from TABLE.
TABLE fixes the fold and syntax capabilities of the compiled program.
Only ordinary (first match) syntax and the built-in translation are
compiled here.  Syntax instructions read live maps.  Syntax-dependent set
bitmaps add their generation and table key to the cache entry.
An entry is [TABLE PRIVATE-PATTERN ANSWER ...]; nil ANSWER records a decline.
KNOWN-MISS skips lookup when the caller already probed the same table.
ANY-CASE-TABLE is non-nil when TABLE holds programs for the standard case
table only.  It is the table for programs that hold under every case table,
and an entry whose program doesn't depend on the case table names it."
  (let ((last (unless known-miss nlre--nat-last)))
    (if (and last (eq table (aref last 0)) (equal re (aref last 1))
             ;; Plain entries have no live bitmap owner to validate.
             (or (= (length last) 3) (nlre--nat-cache-valid-p last)))
        (aref last 2)
      (let ((cached (unless known-miss (gethash re table))))
        (unless (and cached (nlre--nat-cache-valid-p cached))
          (let* ((src (if literal (regexp-quote re) re))
                 (nlre--nat-allow-syn syntax)
                 (nlre--nat-allow-cls classes)
                 (prog (or (and literal (not fold)
                                (nlre--nat-wide-literal-program re))
                           (and classes syntax
                                (nlre--nat-reuse-syntax-program src fold))
                           (if any-case-table
                               (let ((nlre--nat-standard-fold t))
                                 (prog1 (nlre--nat-compile src fold)
                                   (when (eq nlre--nat-standard-fold 'used)
                                     (setq any-case-table nil))))
                             (nlre--nat-compile src fold))))
                 (answer (and prog
                              ;; Category atoms decline during compilation
                              ;; when neither syntax nor class capability is set.
                              (if classes
                                  (if (eq classes t)
                                      ;; A buffer can decline before its syntax
                                      ;; propertizer finishes; the string fallback
                                      ;; still needs word/symbol assertions.
                                      (or (/= 0 (logand (aref prog 8) 112))
                                          (>= (aref prog 9) 64))
                                    t)
                                t)
                              ;; The group count (at most 230) is word 1.
                              (cons prog (aref prog 4))))
                 (key (copy-sequence re)))
            (when (>= (hash-table-count table) 2000) (clrhash table))
            (setq cached
                  (if (and answer (> (logand (aref prog 8) 64) 0))
                      (progn
                        ;; SRC is dead after compilation; keep the hit frame small.
                        (setq src (nlre--nat-syntax-key))
                        (nlre--nat-publish-syntax src)
                        (vector (or any-case-table table) key answer
                                nlre--syntax-cache-generation src))
                    (vector (or any-case-table table) key answer)))
            (puthash key cached table)))
        (setq nlre--nat-last cached)
        (aref cached 2)))))

(defun nlre--nat-canon-others (c)
  "The characters other than C in its case class."
  (let ((other (aref nlre--nat-canon-eqv c)) (all nil) (n 0))
    (while (and (integerp other) (/= other c) (< n 32))
      (setq all (cons other all)
            n (1+ n)
            other (aref nlre--nat-canon-eqv other)))
    all))

(defun nlre--nat-canon-ast (node)
  "Widen each literal and set of parse tree NODE to its case classes.
The result is compiled without case folding.  Back references and the upper
and lower classes need translation in the matcher, so they decline."
  (cond
   ((not (consp node)) node)
   ((eq (car node) :lit)
    (let ((others (nlre--nat-canon-others (nth 1 node))))
      (if others
          (list :alt (mapcar (lambda (c) (list (list :lit c)))
                             (cons (nth 1 node) others)))
        node)))
   ((eq (car node) :set)
    ;; GNU: under a translation [:upper:] and [:lower:] both match a
    ;; character of either case.
    (when (or (memq 'upper (nth 3 node)) (memq 'lower (nth 3 node)))
      (setq node (copy-sequence node))
      (setcar (nthcdr 3 node) (append '(upper lower) (nth 3 node))))
    (let ((ranges (nth 2 node)) (more nil))
      (dolist (range ranges)
        (let ((c (car range)))
          (while (<= c (cdr range))
            (dolist (other (nlre--nat-canon-others c))
              (setq more (cons (cons other other) more)))
            (setq c (1+ c)))))
      (if more
          (let ((copy (copy-sequence node)))
            (setcar (nthcdr 2 copy) (append ranges more))
            ;; Recompute nothing from the old ranges.
            (when (nthcdr 4 copy) (setcar (nthcdr 4 copy) nil))
            copy)
        node)))
   ((eq (car node) :backref)
    ;; The matcher compares the two captures through the case table.
    (setq nlre--nat-canon-backref t)
    node)
   (t (cons (nlre--nat-canon-ast (car node))
            (nlre--nat-canon-ast (cdr node))))))

(defun nlre--nat-canon-prepare (regexp)
  "Compile REGEXP for the current case table and leave it for the leaves."
  (when (and (not nlre--nat-canon-eqv) (not search-spaces-regexp)
             nlre--nat-have (not nlre--cap-track) (stringp regexp)
             (> (length regexp) 0) (nlre--current-translate-table))
    (let* ((translation (nlre--current-translate-table))
           (epoch (nlre--ct-epoch))
           (entry (gethash regexp nlre--nat-canon-cache)))
      (unless (and entry (eq translation (aref entry 0))
                   (eql epoch (aref entry 5))
                   (eql nlre--syntax-cache-generation (aref entry 3))
                   (eq (nlre--nat-syntax-key) (aref entry 4)))
        (let* ((nlre--nat-canon-eqv
                (nelisp-casetab--get-extra-slot (current-case-table) 2))
               (nlre--nat-allow-syn t)
               (nlre--nat-allow-cls t)
               (nlre--nat-canon-backref nil)
               (program (and nlre--nat-canon-eqv (nlre--nat-compile regexp nil))))
          (when (and program nlre--nat-canon-backref)
            ;; `nelisp-rx-canonical-flag', in byte 2 of the little-endian
            ;; flags word.
            (aset program 10 (logior (aref program 10)
                                     (ash nelisp-rx-canonical-flag -16))))
          (when (>= (hash-table-count nlre--nat-canon-cache) 500)
            (clrhash nlre--nat-canon-cache))
          (setq entry (vector translation (copy-sequence regexp)
                              (and program (cons program (aref program 4)))
                              nlre--syntax-cache-generation
                              (nlre--nat-syntax-key)
                              (nlre--ct-epoch)))
          (puthash (aref entry 1) entry nlre--nat-canon-cache)))
      (setq nlre--nat-canon-last entry))))

;; Called by the native leaves to prime a `search-spaces-regexp' row.
(defun nlre--nat-spaces-prepare (regexp fold)
  "Compile REGEXP with its space runs replaced, or return nil."
  (let ((pattern (nlre--expand-search-spaces regexp search-spaces-regexp))
        (search-spaces-regexp nil)
        (nlre--nat-allow-syn t)
        (nlre--nat-allow-cls t))
    (nlre--nat-compile pattern fold)))

;; A folded multibyte pattern has its own programs while the current case
;; table is the standard one.  A repeated search
;; whose program holds under every case table returns before that test.

(defun nlre--nat-program (re fold literal)
  "Return (PROGRAM . GROUPS) for RE (a literal string when LITERAL), or nil."
  (let ((table (if literal (if fold nlre--nat-lits-fold nlre--nat-lits)
                 (if fold nlre--nat-progs-fold nlre--nat-progs)))
        (last nlre--nat-last))
    ;; These tables never embed a syntax-dependent bitmap. Class programs
    ;; use their own tables and validate their syntax key in the cache path.
    (if (and last (eq table (aref last 0)) (equal re (aref last 1)))
        (aref last 2)
      (if (and fold literal (multibyte-string-p re)
               (null (nlre--current-translate-table)))
          (nlre--nat-cache-entry re nlre--nat-lits-fold-std fold t nil nil nil table)
        (nlre--nat-cache-entry re table fold literal nil nil)))))

;; Word and symbol assertions read a live syntax map. Both buffer searches
;; and the string assertion route fill the map before running these programs.

(defvar nlre--nat-sprogs (make-hash-table :test 'equal)
  "Regexp -> (PROGRAM . GROUPS) or :no for the buffer routes, case-sensitive.")

(defvar nlre--nat-sprogs-fold (make-hash-table :test 'equal)
  "Like `nlre--nat-sprogs' for case-folding searches.")

(defun nlre--nat-program-syn (re fold)
  "Like `nlre--nat-program' for a regexp RE, also compiling word and symbol
assertions."
  (let ((table (if fold nlre--nat-sprogs-fold nlre--nat-sprogs))
        (last nlre--nat-last-search))
    (if (and last (eq table (aref last 0)) (equal re (aref last 1)))
        (aref last 2)
      (prog1
          (if (and fold (multibyte-string-p re)
                   (null (nlre--current-translate-table)))
              (nlre--nat-cache-entry re nlre--nat-sprogs-fold-std fold nil t nil nil table)
            (nlre--nat-cache-entry re table fold nil t nil))
        (setq nlre--nat-last-search nlre--nat-last)))))

(defun nlre--nat-reuse-syntax-program (regexp fold)
  "Reuse REGEXP's cached word/symbol assertion program for a class caller.
Programs are private immutable strings. Exclude consuming class opcodes,
syntax-dependent bitmaps and category context; their compilation capability
or table key can differ between these caches. Shared programs also share
the immutable syntax proof, avoiding a second scan on cold fontification."
  (let* ((entry (gethash regexp (if fold nlre--nat-sprogs-fold nlre--nat-sprogs)))
         (answer (and entry (nlre--nat-cache-valid-p entry) (aref entry 2)))
         (program (car answer)))
    (and program (= (logand (aref program 8) 112) 16)
         (< (aref program 9) 64)
         program)))

(defun nlre--nat-syn-ensure ()
  "Fill the syntax map after the selected syntax table changes.
Slot 204+C holds 1 for a word constituent, 2 for a symbol constituent, else
0, read through the predicates of the Lisp matcher.  The map is reused while
the table object and `nlre--syntax-cache-generation' are unchanged."
  (nlre--nat-unspill)
  (nlre--install-syntax-cache-hook)
  (let ((key (nlre--nat-syntax-key)))
    (unless (and (eq key nlre--nat-syn-key)
                 (= nlre--syntax-cache-generation nlre--nat-syn-gen))
      (nlre--nat-maps-fill key))))

;; The class map (caps slots 332..459) feeds SYNCLS.  Same cache contract as
;; the word/symbol map: reused while the table object and
;; `nlre--syntax-cache-generation' are unchanged, so a raw `aset' on a syntax
;; table (which neither changes the object nor the generation) is not seen
;; until `nlre-clear-syntax-cache'; the Lisp predicates read the live table.

(defvar nlre--nat-cls-key nil
  "The syntax table `nlre--nat-caps' slots 332..459 were filled from.")

(defvar nlre--nat-cls-gen -1
  "`nlre--syntax-cache-generation' when the class map was filled.")

;; Char-table write epoch (F415).  GNU reads the live syntax table on every
;; lookup, so a raw `aset', `set-char-table-range' or `set-char-table-parent'
;; (on the table, its parent or the standard table) is seen at once.  The maps
;; below are reused while the table object and `nlre--syntax-cache-generation'
;; are unchanged, which does not see such writes.  Every char-table write
;; bumps `nelisp--chartab-lisp-epoch' (Lisp writers) or the native counter
;; read by `nelisp--char-table-epoch'; their sum only increases.
;; `nlre--ct-epoch-sync' runs from `nlre--install-syntax-cache-hook' and, when
;; the sum moved, voids the generation stamp of the assertion map, the class
;; map and the setup answer so each is refilled by its next user.  Compiled
;; pattern caches are untouched, as in GNU.
;; Owner: scripts/nelisp-stdlib-prelude.el.  Here only the special declaration
;; and a host-load fallback, so the name has a single definition site.

(defvar nelisp--chartab-lisp-epoch)

(unless (boundp 'nelisp--chartab-lisp-epoch) (set 'nelisp--chartab-lisp-epoch 0))

(defvar nlre--ct-epoch-native (fboundp 'nelisp--char-table-epoch)
  "Non-nil when the native char-table write counter exists (resolved at load).")

(defvar nlre--ct-seen -1
  "Char-table epoch at the last `nlre--ct-epoch-sync'.")

(defun nlre--ct-epoch ()
  "Sum of the native and the Lisp char-table write counters."
  (+ (if nlre--ct-epoch-native (funcall 'nelisp--char-table-epoch) 0)
     nelisp--chartab-lisp-epoch))

(defvar nlre--entry-context-state nil
  "Current pair of regexp entry validity word and effective context.")

(defun nlre--entry-context-read ()
  "Read the state writers own for a regexp entry.
Point, bounds, and buffer text belong to an invocation. Where text properties
exist, use the property component of the modified tick for in-place edits."
  (let ((intervals (and nelisp--current-buffer (aref nelisp--current-buffer 9))))
    (list nelisp--current-buffer
          case-fold-search search-spaces-regexp inhibit-changing-match-data
          parse-sexp-lookup-properties syntax-propertize-function
          syntax-propertize--done char-property-alias-alist default-text-properties
          intervals (and intervals (- (buffer-modified-tick) (buffer-chars-modified-tick)))
          (current-case-table) (syntax-table) (category-table)
          nelisp-casetab--epoch (nlre--ct-epoch)
          (and nlre--have-function-epoch (nelisp--function-epoch))
          (and (fboundp 'nelisp--string-content-epoch) (nelisp--string-content-epoch))
          nlre--cap-track)))

(defun nlre--entry-context-refresh ()
  "Return the validity word for the effective regexp entry context.
Compare identities for table owners. Their writers advance the table epoch.
The selected buffer and variable readers resolve effective local and dynamic
values. Function-cell writers also cover changes to advice and translation."
  (let* ((context (nlre--entry-context-read))
         (fresh context)
         (saved (cdr nlre--entry-context-state)))
    (while (and saved fresh (eq (car fresh) (car saved)))
      (setq fresh (cdr fresh) saved (cdr saved)))
    (when fresh
      (setq nlre--entry-context-state
            (cons (1+ (or (car nlre--entry-context-state) 0))
                  context)))
    (car nlre--entry-context-state)))

(defun nlre--ct-epoch-sync ()
  "Void the syntax maps when a char-table was written since the last call."
  (let ((e (nlre--ct-epoch)))
    (unless (eql e nlre--ct-seen)
      (setq nlre--ct-seen e
            nlre--nat-syn-gen -1
            nlre--nat-cls-gen -1
            nlre--setup-syntax-gen -1))))

(defun nlre--nat-cls-code (table c)
  "GNU class code (0..15) of ASCII char C under TABLE as `nlre--syntax-p' reads
it; 16 (the exec declines) when that predicate has no answer."
  (if (symbolp table)
      (if (eq table t)
          (let ((sc (nlre--provider-char-syntax c)) (k 0))
            (while (and (< k 16) (not (eq (aref nlre--syntax-designators k) sc)))
              (setq k (1+ k)))
            k)
        16)
    (let ((e (aref table c)))
      (cond ((not (consp e)) 0)
            ((integerp (car e)) (logand (car e) 255))
            (t 16)))))

(defvar nlre--nat-fill-epoch nil
  "`nlre--ct-seen' when the active syntax maps were filled or restored.")

(defvar nlre--nat-maps-cache (make-hash-table :test 'eq :weakness 'key)
  "Syntax table -> [CAPS GENERATION EPOCH SEQUENCE]: an inactive capture vector
whose maps (slots 204..459) were filled from that table.  The value never
holds the key, so a dropped table frees its entry.")

(defvar nlre--nat-maps-seq 0
  "Counter ordering `nlre--nat-maps-cache' entries; the smallest is evicted.")

(defconst nlre--nat-maps-cache-size 4
  "Number of inactive syntax-map vectors kept besides the active one.")

(defun nlre--nat-maps-fill-1 (key reuse)
  "Fill the maps of `nlre--nat-caps' for KEY.
A non-nil REUSE keeps the maps already in the vector; it is `key' when the
syntax slot holds KEY itself and t when it holds t."
  (setq nlre--syntax-table nil)
  (let* ((table (if reuse
                    (progn (aset nlre--nat-caps nelisp-rx-context-syntax-slot
                                 (if (eq reuse 'key) key t))
                           nil)
                  (nlre--setup-syntax-table)))
         (vals (and (not reuse) (not (symbolp table))
                    (fboundp 'emacs-char-table-ascii-values)
                    (emacs-char-table-ascii-values table)))
         (cls (>= (length nlre--nat-caps) 460))
         (c (if reuse 128 0)))
    (when (< (length nlre--nat-caps) nelisp-rx-capture-length)
      (setq nlre--nat-caps (vconcat nlre--nat-caps (make-vector (- nelisp-rx-capture-length (length nlre--nat-caps)) -1))))
    ;; Live roots for the native character helpers, following category context.
    ;; A restored vector carries slots 466..469 over from the vector it replaced.
    (unless reuse
      (aset nlre--nat-caps nelisp-rx-context-syntax-slot table)
      (aset nlre--nat-caps nelisp-rx-context-scripts-slot
            (if (boundp 'emacs-word-boundary-data-starts)
                (or nlre--nat-script-data
                    (setq nlre--nat-script-data (vector emacs-word-boundary-data-starts
                                                       emacs-word-boundary-data-codes)))
              (and (boundp 'char-script-table) char-script-table)))
      (nlre--nat-context-fill))
    (while (< c 128)
      (let ((code (if vals
                      (let ((e (aref vals c)))
                        (cond ((not (consp e)) 0)
                              ((integerp (car e)) (logand (car e) 255))
                              (t 16)))
                    (nlre--nat-cls-code table c))))
        (if cls (aset nlre--nat-caps (+ 332 c) code))
        (aset nlre--nat-caps (+ 204 c)
              (if (= code 2) 1
                (if (= code 3) 2
                  (if (= code 16)
                      (if (nlre--word-p c) 1 (if (nlre--symbol-p c) 2 0))
                    0)))))
      (setq c (1+ c))))
  (setq nlre--syntax-table nil
        nlre--nat-syn-key key
        nlre--nat-syn-gen nlre--syntax-cache-generation
        nlre--nat-fill-epoch nlre--ct-seen)
  (if (>= (length nlre--nat-caps) 460)
      (setq nlre--nat-cls-key key
            nlre--nat-cls-gen nlre--syntax-cache-generation)))

(defun nlre--nat-maps-evict ()
  "Drop the oldest inactive vector while the cache is over its size."
  (while (> (hash-table-count nlre--nat-maps-cache) nlre--nat-maps-cache-size)
    (let ((oldest nil) (low nil))
      (maphash (lambda (k e)
                 (when (or (null low) (< (aref e 3) low))
                   (setq oldest k low (aref e 3))))
               nlre--nat-maps-cache)
      (remhash oldest nlre--nat-maps-cache))))

(defun nlre--nat-maps-fill (key)
  "Fill the assertion map (slots 204..331) and the class map (332..459).
KEY is the current syntax table object.  One read of each ASCII entry feeds
both maps: class code 2 (word) gives 1 and 3 (symbol) gives 2 in the assertion
map, any other code gives 0, and code 16 (no answer) asks the predicates.
The ASCII values come from one bulk read when the table has one.
A table whose maps were filled before and are still valid (same table,
`nlre--syntax-cache-generation' and char-table write epoch) is switched to by
exchanging the whole capture vector: the active vector is kept under its
table and the other one becomes `nlre--nat-caps'.  Slots 470 (case owner)
and 471 (syntax state) belong to the process, not to a table, and move along."
  (let ((old nlre--nat-caps) (okey nlre--nat-syn-key)
        (gen nlre--syntax-cache-generation))
    (if (or (null key) (null okey) (eq okey key)
            (< (length old) nelisp-rx-context-length))
        (nlre--nat-maps-fill-1 key nil)
      (let* ((e (gethash key nlre--nat-maps-cache))
             (hit (and e (= (aref e 1) gen) (eql (aref e 2) nlre--ct-seen)
                       (if (aref e 4) 'key t)))
             (v (if e (aref e 0) (make-vector (length old) -1))))
        (when e (remhash key nlre--nat-maps-cache))
        (when (and (eql nlre--nat-syn-gen gen) (eql nlre--nat-cls-gen gen)
                   (eq nlre--nat-cls-key okey)
                   (eql nlre--nat-fill-epoch nlre--ct-seen))
          (setq nlre--nat-maps-seq (1+ nlre--nat-maps-seq))
          (let ((answer (aref old nelisp-rx-context-syntax-slot)))
            (when (or (eq answer okey) (eq answer t))
              (puthash okey (vector old gen nlre--ct-seen nlre--nat-maps-seq
                                    (eq answer okey))
                       nlre--nat-maps-cache))))
        (aset v nelisp-rx-context-case-owner-slot
              (aref old nelisp-rx-context-case-owner-slot))
        (aset v nelisp-rx-context-syntax-state-slot
              (aref old nelisp-rx-context-syntax-state-slot))
        (when hit
          (let ((slot nelisp-rx-context-scripts-slot))
            (while (< slot nelisp-rx-context-case-owner-slot)
              (aset v slot (aref old slot))
              (setq slot (1+ slot)))))
        ;; The inactive vector must not root the table it was filled from.
        (aset old nelisp-rx-context-syntax-slot -1)
        (aset old nelisp-rx-context-syntax-state-slot -1)
        (setq nlre--nat-caps v)
        (nlre--nat-maps-evict)
        (nlre--nat-maps-fill-1 key hit)))))

(defun nlre--nat-cls-fill ()
  "Fill the class map of `nlre--nat-caps' for the current syntax table.
A refill also fills the assertion map (`nlre--nat-maps-fill').
Nothing to do, in the usual case, while the table object, the generation,
the char-table write epoch and the public `modify-syntax-entry' are those
of the last call."
  (nlre--nat-unspill)
  (let ((key (and nlre--syntax-table-reader (funcall nlre--syntax-table-reader))))
    (unless (and (eq key nlre--nat-cls-key)
                 (= nlre--syntax-cache-generation nlre--nat-cls-gen)
                 nlre--syntax-cache-wrapper
                 (eq nlre--syntax-cache-wrapper
                     (symbol-function 'modify-syntax-entry))
                 ;; The same sum as `nlre--ct-epoch', without its frames.
                 (eql (+ (if nlre--ct-epoch-native
                             (funcall 'nelisp--char-table-epoch) 0)
                         nelisp--chartab-lisp-epoch)
                      nlre--ct-seen))
      (nlre--install-syntax-cache-hook)
      (unless (and (eq key nlre--nat-cls-key)
                   (= nlre--syntax-cache-generation nlre--nat-cls-gen))
        (nlre--nat-maps-fill key)))))

;; Class programs (SYNCLS) have their own cache and are tried after the
;; native routes that support assertions without consuming syntax classes.

(defvar nlre--nat-cls-enable t
  "Non-nil lets class atoms (\\w \\sC ...) run on the native matcher.
Default t since F415: the class map is voided by `nlre--ct-epoch-sync' when any
char-table was written, so a raw `aset' on a syntax table is seen.")

(defvar nlre--nat-cprogs (make-hash-table :test 'equal)
  "Regexp -> (PROGRAM . GROUPS) of a class program, or :no; case-sensitive.")

(defvar nlre--nat-cprogs-fold (make-hash-table :test 'equal)
  "Like `nlre--nat-cprogs' for case-folding searches.")

(defun nlre--nat-program-cls (re fold)
  "Return (PROGRAM . GROUPS) for RE with syntax reads or a syntax bitmap.
Include word/symbol assertions: a buffer route can decline before the
string fallback, whose subject has independently checked syntax properties."
  (let ((table (if fold nlre--nat-cprogs-fold nlre--nat-cprogs))
        (last nlre--nat-last))
    ;; A three-slot entry reads the current maps during matching. Only a
    ;; larger entry embeds a syntax bitmap and must validate its table.
    (if (and last (= (length last) 3) (eq table (aref last 0))
             (equal re (aref last 1)))
        (aref last 2)
      (nlre--nat-cache-entry re table fold nil t t))))

(defconst nlre--nat-proof-widths
  [1 2 3 1 34 1 1 1 1 2 3 2 2 3 2 0 1 1 1 1 1 1 3 3 33 1 4 2 4 0 0 0 0 0 2 35 2 4 4]
  "Instruction widths for the syntax-property proof; zero means decline.
Word assertions use the proved membership; non-ASCII neighbours decline
in the native VM. Category fastmaps still decline this proof.
REPEAT 15 and variable-width literal SET/REPEAT 32/33 are decoded separately.
Syntax-dependent range bitmaps and category programs remain conservative.")

(defvar nlre--nat-syntax-proofs (make-hash-table :test 'eq)
  "Immutable native program -> (CLASS-SIGNATURES . MASKS), or :no.
Only programs which actually need the property proof populate this cache.")

(defmacro nlre--nat-property-independent-p (program)
  "PROGRAM's compiler proof that it has no syntax-property reads.
The named layout supplies the bit; expansion adds only a byte/mask test.
POSIX sets can depend on the syntax TABLE while ignoring its text properties."
  `(nelisp-rx-property-free-layout test ,program))

(defun nlre--nat-read-syntax-masks (program)
  "Return (t . MASKS) for a program whose syntax reads can be proved safe."
  (when (and (>= (length program) (* 4 nlre--nat-header))
             (= 0 (logand (length program) 3)))
    (let ((pc nlre--nat-header) (end (ash (length program) -2))
          (masks nil) (valid t))
      (while (and valid (< pc end))
        (let* ((op (aref program (* 4 pc)))
               (width (if (< op 39) (aref nlre--nat-proof-widths op) 0)))
          (when (or (= op 32) (= op 33))
            (let* ((at (if (= op 33) (+ pc 3) pc))
                   (atom (and (< at end) (aref program (* 4 at)))))
              (setq width
                    (cond
                     ((eq atom 35) (+ 3 nelisp-rx-posix-words))
                     ((and (eq atom 32) (< (1+ at) end)
                           (= 0 (logand (aref program 8) 64)))
                      (let* ((p (* 4 (1+ at)))
                             (count (logior (aref program p)
                                            (ash (aref program (+ p 1)) 8)
                                            (ash (aref program (+ p 2)) 16)
                                            (ash (aref program (+ p 3)) 24))))
                        (+ (- at pc) 34 (* 2 count))))
                     (t 0)))))
          (when (= op 15)
            (let ((atom (and (< (+ pc 3) end)
                             (aref program (* 4 (+ pc 3))))))
              (setq width (if (memq atom '(1 2 3 4))
                              (+ 3 (aref nlre--nat-proof-widths atom)) 0))))
          (if (or (= width 0) (> (+ pc width) end))
              (setq valid nil)
            (when (= op 22)
              (let* ((p (* 4 (1+ pc)))
                     (mask (logior (aref program p)
                                   (ash (aref program (+ p 1)) 8)
                                   (ash (aref program (+ p 2)) 16)
                                   (ash (aref program (+ p 3)) 24))))
                (unless (memq mask masks) (push mask masks))))
            (setq pc (+ pc width)))))
      (and valid (= pc end) (cons t masks)))))

(defun nlre--nat-syntax-masks (program)
  "Return PROGRAM's cached syntax equivalence classes and consuming masks.
Native program strings are private immutable compiler results. Signatures
encode the same word/symbol/space families and every consuming mask; syntax
table codes and live property values are still read at each proof."
  (let ((cached (gethash program nlre--nat-syntax-proofs)))
    (if cached
        (unless (eq cached :no) cached)
      (let ((proof (nlre--nat-read-syntax-masks program)))
        (when proof
          (let ((classes (make-vector 16 0)) (code 0))
            (while (< code 16)
              (let ((signature (cond ((= code 0) 0) ((= code 2) 1)
                                     ((= code 3) 2) (t 3)))
                    (bit 4) (masks (cdr proof)))
                (while masks
                  (unless (= 0 (logand (car masks) (ash 1 code)))
                    (setq signature (logior signature bit)))
                  (setq masks (cdr masks) bit (* bit 2)))
                (aset classes code signature))
              (setq code (1+ code)))
            (setcar proof classes)))
        (when (>= (hash-table-count nlre--nat-syntax-proofs) 2000)
          (clrhash nlre--nat-syntax-proofs))
        (puthash program (or proof :no) nlre--nat-syntax-proofs)
        proof))))

(defun nlre--nat-syntax-span-safe-p (value classes position stop string)
  "Whether the syntax VALUE leaves CLASSES unchanged for each character of a span.
POSITION and STOP are zero-based offsets; STRING is the subject string, or nil
for the current buffer.  A raw descriptor must hold a code below 16 and not 13,
and every character must be ASCII."
  (and (consp value) (integerp (car value))
       (let ((code (logand (car value) 255)) (safe t))
         (and (/= code 13) (< code 16)
              (progn
                (while (and safe (< position stop))
                  (let ((character (if string (aref string position)
                                     (char-after (1+ position)))))
                    (setq safe
                          (and character (< character 128)
                               (let ((base (aref nlre--nat-caps (+ 332 character))))
                                 (and (<= 0 base) (< base 16)
                                      (= (aref classes base) (aref classes code)))))))
                  (setq position (1+ position)))
                safe)))))

(defun nlre--nat-syntax-proof-intervals (root end classes)
  "Prove live native intervals ROOT safe through END using CLASSES.
The caller has excluded aliases/defaults, overlays and unprepared syntax.
Walk every interval once, without re-searching the tree for each boundary.
Read category symbol plists and syntax cons cells live, including raw edits."
  (let ((node root) (stack nil) (position 0) (limit (1- end)) (safe t))
    (while node
      (push node stack)
      (setq node (aref node 0)))
    (while (and stack safe (< position limit))
      (setq node (pop stack))
      (let ((tail (aref node 3)) (value nil) (found nil)
            (stop (min limit (+ position (aref node 2)))))
        (while (and (consp tail) (not found))
          (cond
           ((eq (car tail) 'syntax-table)
            (setq value (cadr tail) found t))
           ((and (eq (car tail) 'category) (symbolp (cadr tail)))
            (setq value (get (cadr tail) 'syntax-table))))
          (setq tail (cddr tail)))
        (when (and value
                   (not (nlre--nat-syntax-span-safe-p value classes position stop nil)))
          (setq safe nil))
        (setq position (+ position (aref node 2))))
      (setq node (aref node 1))
      (while node
        (push node stack)
        (setq node (aref node 0))))
    safe))

(defun nlre--nat-syntax-proof-ranges (root ranges end classes)
  "Prove the intervals of ROOT inside RANGES safe through END using CLASSES.
RANGES are the (START . END) offset ranges from `nelisp--syntax-keys-ranges',
which contain every interval with a syntax-table or category key.  Visit only
those intervals, finding each again from its offset; read plists, category
symbol plists and syntax descriptors live, exactly as the full walk does."
  (let ((limit (1- end)) (safe t))
    (while (and ranges safe (< (caar ranges) limit))
      (let ((lo (caar ranges)) (hi (min limit (cdar ranges))))
        (nelisp--tp-do-span (node position root lo hi stop)
          (let ((tail (aref node 3)) (value nil) (found nil))
            (while (and (consp tail) (not found))
              (cond
               ((eq (car tail) 'syntax-table)
                (setq value (cadr tail) found t))
               ((and (eq (car tail) 'category) (symbolp (cadr tail)))
                (setq value (get (cadr tail) 'syntax-table))))
              (setq tail (cddr tail)))
            (when (and value
                       (not (nlre--nat-syntax-span-safe-p
                             value classes position
                             (min limit (+ position (aref node 2))) nil)))
              (setq safe nil stop t)))))
      (setq ranges (cdr ranges)))
    safe))

(defun nlre--nat-inline-properties-ready-p (program &optional end string)
  "Whether PROGRAM can use native syntax reads without a Lisp callback.
GNU POSIX word/space bitmaps use global syntax, independently of properties.
Only syntax atoms and assertions need the live interval lookup."
  (and (stringp program) (>= (length program) (* 4 nlre--nat-header))
       (>= (length nlre--nat-caps) nelisp-rx-context-length)
       (or (= 0 (logand (aref program 8) 48))
           (and (not (and (boundp 'char-property-alias-alist)
                          (assq 'syntax-table char-property-alias-alist)))
                (or string
                    (and (or (not (and (boundp 'syntax-propertize-function)
                                       syntax-propertize-function))
                             (and (boundp 'syntax-propertize--done)
                                  (integerp syntax-propertize--done)
                                  (>= syntax-propertize--done
                                      (if end
                                          (min (point-max)
                                               (+ end (if (/= 0 (logand (aref program 8) 16)) 1 0)))
                                        (point-max)))))
                         (null (aref nelisp--current-buffer 6))))))))

(defconst nlre--nat-syntax-default-slot 4)

(defconst nlre--nat-syntax-codes-slot 5)

(defconst nlre--nat-syntax-generation-slot 6)

(defconst nlre--nat-syntax-no-limit (ash 1 40))

(defvar nlre--nat-syntax-state
  (vector nil 0 0 nil nil (make-vector 128 nil) 0 nlre--nat-syntax-no-limit nil nil)
  "Native syntax context:
[ROOT LAST-BYTE LAST-CHARACTER TABLE DEFAULT ASCII-CODES GENERATION DONE ASKED
ALIASES].
The two cursor fields hold tagged fixnums and are reset for each subject.
DONE is the first character index whose syntax is not known yet; the matcher
stores in ASKED a position at or beyond it that it needed.  Only
`nlre--nat-pending-run' lowers DONE, and it restores both.")

(defun nlre--nat-prepare-syntax-subject (string &optional buffer table)
  "Borrow the live syntax context for one callback-free native call.
TABLE is the current syntax table when the caller has just read it."
  (aset nlre--nat-caps nelisp-rx-context-syntax-state-slot
	(if (not parse-sexp-lookup-properties) -1
	  (let
	      ((root
		(if buffer (aref buffer 9)
		  (gethash string nelisp--tp-string-properties))))
	    (if
		(or root
		    (and (boundp 'default-text-properties)
			 (plist-get default-text-properties
				    'syntax-table)))
		(progn
		  (aset nlre--nat-syntax-state 0 root)
		  (aset nlre--nat-syntax-state 1 0)
		  (aset nlre--nat-syntax-state 2 0)
		  (aset nlre--nat-syntax-state 3 (or table (syntax-table)))
		  (aset nlre--nat-syntax-state
			nlre--nat-syntax-default-slot
			(and (boundp 'default-text-properties)
			     (plist-get default-text-properties
					'syntax-table)))
		  (let
		      ((generation
			(1+
			 (aref nlre--nat-syntax-state
			       nlre--nat-syntax-generation-slot))))
		    (when (>= generation 16777216)
		      (fillarray
		       (aref nlre--nat-syntax-state
			     nlre--nat-syntax-codes-slot)
		       nil)
		      (setq generation 1))
		    (aset nlre--nat-syntax-state
			  nlre--nat-syntax-generation-slot generation))
		  nlre--nat-syntax-state)
	      -1)))))

;; ---- Per-buffer memo of the syntax-property proof ----
;; `nlre--nat-syntax-properties-safe-p' proves that the syntax-table and
;; category properties of the text a native search reads cannot change its
;; result.  Walking them again for every search of a colouring pass is the
;; dominant cost of Perl and shell highlighting, so the walk is remembered per
;; owner buffer and class vector: FRONTIER is the offset below which the text
;; has been examined, SPANS the unsafe (START . END) offset ranges found there,
;; highest first.  A question for FROM..END examines only FRONTIER..END and
;; answers nil exactly when an unsafe span meets FROM..END.
;; The memo is dropped (never consulted) while any of these changed:
;;  - the owner's text tick, tree or exposure (a live interval plist handed out);
;;  - the syntax table object, `nlre--syntax-cache-generation' or the
;;    char-table write epoch, which `nlre--nat-caps' follows;
;;  - a remembered descriptor's class code (`setcar'), or a category symbol's
;;    `syntax-table' property, each read live on every question.
;; Writers that add, replace or remove a key call `nelisp--synmemo-clip', which
;; keeps the text below the change.

(defvar nlre--synmemo-hits 0
  "Number of proofs answered through the memo; tests read it.")

(defvar nlre--synmemo-walks 0
  "Number of times the memo examined text; tests read it.")

(defun nlre--synmemo-visit (m e root lo hi)
  "Examine the intervals of ROOT overlapping offsets LO..HI for entry E of memo M.
Record unsafe spans and the descriptors read.  Return nil once more than 32
descriptors and category symbols were seen: the memo is then switched off."
  (let ((classes (aref e 0)) (seen (aref m 4)) (n (aref m 5)) (spans (aref e 2))
        (ok t))
    (nelisp--tp-do-span (node position root lo hi stop)
      (let ((tail (aref node 3)) (value nil) (found nil))
        (while (and (consp tail) (not found))
          (cond
           ((eq (car tail) 'syntax-table)
            (setq value (cadr tail) found t))
           ((and (eq (car tail) 'category) (symbolp (cadr tail)))
            (setq value (get (cadr tail) 'syntax-table))
            (unless (assq (cadr tail) seen)
              (setq seen (cons (cons (cadr tail) value) seen) n (1+ n)))))
          (setq tail (cddr tail)))
        (when value
          (when (and (consp value) (not (assq value seen)))
            (setq seen (cons (cons value (car value)) seen) n (1+ n)))
          (when (> n 32) (setq ok nil stop t))
          (when ok
            (let ((from (if (> position lo) position lo))
                  (to (+ position (aref node 2))))
              (when (> to hi) (setq to hi))
              (when (and (< from to)
                         (not (nlre--nat-syntax-span-safe-p value classes from to nil)))
                (if (and spans (= (cdar spans) from))
                    (setcdr (car spans) to)
                  (setq spans (cons (cons from to) spans)))))))))
    (aset m 4 seen)
    (aset m 5 n)
    (aset e 2 spans)
    ok))

(defun nlre--synmemo-ask (classes end from keys0)
  "Answer the syntax-property proof of the current buffer from its memo.
CLASSES is the class vector of the program, END the one-based position past
the last character the search can read, FROM the one-based first position it
can read (nil for the buffer start).  KEYS0 is the answer of
`nelisp--syntax-keys-ranges' when the caller already has it, else :none.
Return t or nil, or :decline when the memo cannot serve this buffer or
question and the caller must walk as before."
  (let* ((b nelisp--current-buffer)
         (owner (if (or (bound-and-true-p emacs-buffer-builtins--indirect-made)
                        (and (boundp 'emacs-buffer--indirect-base-by-name)
                             (> (hash-table-count emacs-buffer--indirect-base-by-name) 0)))
                    (nelisp--syntax-keys-owner b)
                  b))
         (root (aref owner 9))
         (tick (aref owner 11))
         (m nil))
    (if (not (and root (eq (aref b 9) root)
                  (= (aref root 4) (aref owner 14))
                  (fboundp 'emacs-buffer-builtins--native-text-properties-at)
                  (not (and nelisp--syntax-exposed-buffers
                            (gethash owner nelisp--syntax-exposed-buffers)))))
        :decline
      (setq m (gethash owner nelisp--synmemo-table))
      (unless (and m (eql (aref m 0) tick)
                   (eq (aref m 1) nlre--nat-cls-key)
                   (eql (aref m 2) nlre--syntax-cache-generation)
                   (eql (aref m 3) nlre--ct-seen)
                   (let ((l (aref m 4)) (same t))
                     (while (and l same)
                       (let ((k (car (car l))))
                         (setq same (if (consp k)
                                        (eq (car k) (cdr (car l)))
                                      (eq (get k 'syntax-table) (cdr (car l))))))
                       (setq l (cdr l)))
                     same))
        (setq m (puthash owner
                         (vector tick nlre--nat-cls-key nlre--syntax-cache-generation
                                 nlre--ct-seen nil 0 nil nil)
                         nelisp--synmemo-table)))
      (let ((l (aref m 6)) (e nil) (lim (1- end)))
        (while (and l (not e))
          (let ((c (aref (car l) 0)))
            (when (or (eq c classes) (equal c classes)) (setq e (car l))))
          (setq l (cdr l)))
        (cond
         ((and e (>= (aref e 1) lim)))
         ((aref m 7) (setq e :decline))
         (t
          (let ((keys (if (eq keys0 :none) (nelisp--syntax-keys-ranges t) keys0))
                (ok t))
            (if (eq keys 'absent)
                (setq e 'absent)
              (unless e
                (setq e (vector classes 0 nil))
                (aset m 6 (cons e (aref m 6))))
              (setq nlre--synmemo-walks (1+ nlre--synmemo-walks))
              (if (consp keys)
                  (while (and keys ok)
                    (let ((lo (if (> (caar keys) (aref e 1)) (caar keys) (aref e 1)))
                          (hi (if (< (cdar keys) lim) (cdar keys) lim)))
                      (when (< lo hi)
                        (setq ok (nlre--synmemo-visit m e root lo hi))))
                    (setq keys (cdr keys)))
                (when (< (aref e 1) lim)
                  (setq ok (nlre--synmemo-visit m e root (aref e 1) lim))))
              (if ok
                  (when (< (aref e 1) lim) (aset e 1 lim))
                (aset m 7 t)
                (setq e :decline))))))
        (cond
         ((eq e :decline) :decline)
         ((eq e 'absent) t)
         (t
          (setq nlre--synmemo-hits (1+ nlre--synmemo-hits))
          (let ((sp (aref e 2)) (low (if from (if (> from 1) (1- from) 0) 0)))
            (while (and sp (>= (caar sp) lim)) (setq sp (cdr sp)))
            (or (null sp) (<= (cdar sp) low)))))))))

(defun nlre--nat-syntax-properties-safe-p (program &optional search-end from)
  "Prove that PROGRAM's global syntax maps equal its effective syntax reads.
No propertizer may run during the native match. Changes within the other
syntax classes are allowed only when every consuming mask is unchanged.
FROM is the first one-based position the search can read: the character before
its start, or nil (the buffer start) when the caller cannot name one."
  (or (nlre--nat-property-independent-p program)
    ;; Every read of a special variable costs about 100 instructions here, so
    ;; the buffer is read once.  The runtime defines all of them at boot.
    (let ((buffer nelisp--current-buffer))
    (when buffer
    (let ((end (if (integerp search-end)
                   (min (1+ (aref buffer 14))
			(max 1
                             (+ search-end
				(if (/= 0 (logand (aref program 8) 16)) 1 0))))
		 (1+ (aref buffer 14)))))
      (and (>= (length nlre--nat-caps) 460)
	   (fboundp 'nelisp-buffer-overlays)
           ;; Reject in O(1), without enumerating every overlay on each search.
           (null (nelisp-buffer-overlays buffer))
	   (and (or (null (aref buffer 7))
                    (= (aref buffer 7) 1))
		(or (null (aref buffer 8))
                    (= (aref buffer 8)
                       (1+ (aref buffer 14)))))
	   (or (not syntax-propertize-function)
               (and (boundp 'syntax-propertize--done)
                    (integerp syntax-propertize--done)
                    (>= syntax-propertize--done end)))
	   (let ((proof (nlre--nat-syntax-masks program)))
             (and proof
		  (progn
                    (nlre--nat-cls-fill)
                    (if (and (not default-text-properties)
                             (not (assq 'syntax-table char-property-alias-alist)))
                        (let ((answer :decline) (keys :none))
                          ;; With nothing remembered, only a buffer that has keys starts a memo.
                          (if (> (hash-table-count nelisp--synmemo-table) 0)
                              (setq answer (nlre--synmemo-ask (car proof) end from :none))
                            (setq keys (nelisp--syntax-keys-ranges t))
                            (unless (eq keys 'absent)
                              (setq answer (nlre--synmemo-ask (car proof) end from keys))))
                          (if (not (eq answer :decline))
                              answer
                            (let ((keys (if (eq keys :none) (nelisp--syntax-keys-ranges t) keys)))
                              (cond
                               ((eq keys 'absent) t)
                               ((consp keys)
                                (nlre--nat-syntax-proof-ranges
                                 (aref buffer 9) keys end (car proof)))
                               (t (nlre--nat-syntax-proof-intervals
                                   (aref buffer 9) end (car proof)))))))
                      (let ((safe t) (p 1) (classes (car proof)))
                        ;; Unchanged characters use the existing native maps.
                        ;; Only property overrides need the equivalence proof.
                        (while (and safe (< p end))
                          (let ((value (get-text-property p 'syntax-table))
                                (next (next-single-property-change p 'syntax-table nil end)))
                            (when (and value
                                       (not (nlre--nat-syntax-span-safe-p
                                             value classes (1- p) (1- next) nil)))
                              (setq safe nil))
                            (setq p next)))
                        safe)))))))))))

(defun nlre--nat-syntax-ranges-absent-p (root ranges low high)
  "Whether no interval of ROOT inside RANGES, clipped to LOW..HIGH,
carries a syntax key.
RANGES are (START . END) zero-based offsets from `nelisp--syntax-keys-ranges',
which contain every interval with a `syntax-table' or `category' key.  An
interval counts when it has a `syntax-table' key (whatever its value) or a
`category' naming a symbol with a `syntax-table' property, read live."
  (let ((absent t))
    (while (and ranges absent)
      (let ((from (max low (caar ranges))) (to (min high (cdar ranges))))
        (when (< from to)
          (nelisp--tp-do-span (node position root from to stop)
            (let ((tail (aref node 3)))
              (while (consp tail)
                (when (or (eq (car tail) 'syntax-table)
                          (and (eq (car tail) 'category) (cadr tail)
                               (or (not (symbolp (cadr tail)))
                                   (get (cadr tail) 'syntax-table))))
                  (setq absent nil stop t tail nil))
                (setq tail (cdr-safe (cdr tail))))))))
      (setq ranges (cdr ranges)))
    absent))

(defun nlre--nat-syntax-keys-absent-p ()
  "Whether the current buffer's accessible text has no `syntax-table' property.
Use the per-owner memo of `nelisp--syntax-keys-ranges'.  When it lists the
ranges that hold a `syntax-table' or `category' key, visit only those, clipped
to the accessible text; otherwise scan the accessible text.  Writing `face'
changes neither memo key, and a buffer that ever handed out a live interval
plist is never remembered, because a caller can add a key to such a plist
without any writer running.  An alias or default for `syntax-table' or
`category' is not described by the ranges, so it takes the scan."
  (let ((keys (nelisp--syntax-keys-ranges t)))
    (cond
     ((eq keys 'absent) t)
     ((and (consp keys) nelisp--current-buffer
           (not (and (boundp 'char-property-alias-alist)
                     (or (assq 'syntax-table char-property-alias-alist)
                         (assq 'category char-property-alias-alist))))
           (not (and (boundp 'default-text-properties)
                     (or (plist-member default-text-properties 'syntax-table)
                         (plist-member default-text-properties 'category)))))
      (nlre--nat-syntax-ranges-absent-p
       (aref nelisp--current-buffer 9) keys (1- (point-min)) (1- (point-max))))
     (t (not (text-property-not-all (point-min) (point-max) 'syntax-table nil))))))

(defvar nlre--nat-unsafe (make-hash-table :test 'eq :weakness 'key)
  "Per program, [BUFFER TICK CLASS-KEY GENERATION END] of a failed proof.
Reusing it only selects the property route, which reads the live properties,
so it ignores where the question starts.  Success is never remembered here.
Only buffers with a `syntax-propertize-function' are remembered.")

(defun nlre--nat-unsafe-p (buffer program end)
  "Whether the proof for PROGRAM already failed in BUFFER up to END or less."
  (let ((m (gethash program nlre--nat-unsafe)))
    (and m (eq (aref m 0) buffer) (eql (aref m 1) (aref buffer 11))
         (eq (aref m 2) nlre--nat-cls-key)
         (eql (aref m 3) nlre--syntax-cache-generation)
         (>= end (aref m 4)))))

(defun nlre--nat-unsafe-note (buffer program end)
  "Remember that the proof for PROGRAM failed in BUFFER up to END; return nil."
  (puthash program (vector buffer (aref buffer 11) nlre--nat-cls-key
                           nlre--syntax-cache-generation end)
           nlre--nat-unsafe)
  nil)

(defun nlre--nat-class-properties-safe-p (program &optional search-end from buffer)
  "Whether the native class program can use buffer-global syntax.
SEARCH-END and FROM bound the text the proof covers, as for
`nlre--nat-syntax-properties-safe-p'; without them it covers the buffer.
BUFFER has already passed the native layout check, when supplied."
  (or (not parse-sexp-lookup-properties)
      (and (not (and (boundp 'syntax-propertize-function) syntax-propertize-function))
           (or (if buffer
                   (null (aref buffer 9))
                 (and (boundp 'nelisp--current-buffer)
                      (let ((current nelisp--current-buffer))
                        (and current (nlre--nat-layout-ok current)
                             (null (aref current 9))))))
               (nlre--nat-syntax-keys-absent-p)))
      (and (stringp program)
           (let* ((buffer (or buffer nelisp--current-buffer))
                  (end (and buffer (or (and (integerp search-end) search-end)
                                       (1+ (aref buffer 14))))))
             (and (not (and buffer (nlre--nat-unsafe-p buffer program end)))
                  (or (nlre--nat-syntax-properties-safe-p program search-end from)
                      ;; Remember it only where text is propertized lazily: other
                      ;; modes (CC) get answers which depend on FROM.  A refusal
                      ;; for narrowing, overlays or pending text is not a verdict.
                      (and buffer syntax-propertize-function
                           (>= syntax-propertize--done end)
                           (not (aref buffer 7)) (not (aref buffer 8))
                           (null (nelisp-buffer-overlays buffer))
                           (nlre--nat-unsafe-note buffer program end))))))))

(defun nlre--nat-cls-ensure (entry &optional search-end from buffer)
  "Ready the syntax maps ENTRY reads; POSIX uses its validated cache owner.
SEARCH-END and FROM bound the text the property proof covers.
BUFFER has already passed the native layout check, when supplied."
  (if (nlre--nat-property-independent-p (car entry))
      ;; Compilation installed the owner; cache validation refreshes its key.
      t
    (and (>= (length nlre--nat-caps) 460)
         (nlre--nat-class-properties-safe-p (car entry) search-end from buffer)
         (progn (nlre--nat-cls-fill) t))))

(defun nlre--nat-string-properties-safe-p (program string)
  "Prove that STRING's live syntax properties preserve PROGRAM's classes.
Only the immutable program signatures are cached. Property values, category
plists and subject characters are reread so raw edits stay visible. Buffer
narrowing and an unfinished buffer propertizer do not govern this subject."
  (or (nlre--nat-property-independent-p program)
    (let ((proof (nlre--nat-syntax-masks program)))
    (when (and proof (>= (length nlre--nat-caps) 460))
      (nlre--nat-cls-fill)
      (let ((classes (car proof)) (position 0) (limit (length string)) (safe t))
        (while (and safe (< position limit))
          (let ((value (get-text-property position 'syntax-table string))
                (next (next-property-change position string limit)))
            (when (and value
                       (not (nlre--nat-syntax-span-safe-p value classes position next string)))
              (setq safe nil))
            (setq position next)))
        safe)))))

(defun nlre--nat-bounded-ast-width (node)
  "Return an upper character width for finite NODE, or nil.
Unknown nodes, backreferences and unbounded repetitions decline. A bound
covers every alternative, including paths preferred over an early match."
  (let ((tag (car node)))
    (cond
     ((memq tag '(:lit :any :set :word :syntax :category)) 1)
     ((memq tag '(:bol :eol :bob :eob :wordedge :symedge)) 0)
     ((eq tag :seq)
      (let ((nodes (nth 1 node)) (width 0))
        (while (and nodes width)
          (let ((part (nlre--nat-bounded-ast-width (pop nodes))))
            (setq width (and part (+ width part)))))
        width))
     ((eq tag :alt)
      (let ((branches (nth 1 node)) (width 0))
        (while (and branches width)
          (let ((part (nlre--nat-bounded-ast-width (list :seq (pop branches)))))
            (setq width (and part (max width part)))))
        width))
     ((eq tag :group) (nlre--nat-bounded-ast-width (nth 2 node)))
     ((memq tag '(:opt :lazyopt)) (nlre--nat-bounded-ast-width (nth 1 node)))
     ((eq tag :bounded)
      (let ((width (nlre--nat-bounded-ast-width (nth 1 node))))
        (and width (* width (nth 2 node))))))))

(defvar nlre--nat-bounded-widths nil
  "Lazy immutable-program width proofs used only by capped windows.")

(defun nlre--nat-bounded-window-width (program regexp)
  "Return PROGRAM's finite width for private REGEXP, memoizing declines.
The caller passes the cache's immutable pattern snapshot, not user text."
  (let* ((table (or nlre--nat-bounded-widths
                    (setq nlre--nat-bounded-widths (make-hash-table :test 'eq))))
         (cached (gethash program table)))
    (if cached (unless (eq cached :no) cached)
      (let ((width (nlre--nat-bounded-ast-width
                    (aref (nlre--parse-tree regexp nil) 4))))
        (when (>= (hash-table-count table) 2000) (clrhash table))
        (puthash program (or width :no) table)
        width))))

(defun nlre--nat-sm-cls-window (regexp string start max-end)
  "Try a finite class program in a capped buffer window.
Accept a hit only when all alternatives at it and every earlier candidate
fit before the ceiling. Otherwise request a larger window without exposing
the truncated match. The window includes the real following character for
word assertions. Unbounded programs retain the portable refusal tracking."
  (let ((fold (and case-fold-search t)))
    (if (or search-spaces-regexp
            (and fold (nlre--search-translate-table regexp string)))
        t
      (let* ((entry (nlre--nat-program-cls regexp fold))
             (width (and entry (nlre--nat-bounded-window-width
                                (car entry) (aref nlre--nat-last 1)))))
        (if (or (null width) (< (length nlre--nat-caps) 460)
                (and (nlre--boundary-properties-p string)
                     (not (nlre--nat-string-properties-safe-p (car entry) string))))
            (if width (nlre--nat-props-sm-cls entry string start max-end width) t)
          ;; POSIX owners and bitmaps are ready after cache validation.
          (unless (nlre--nat-property-independent-p (car entry)) (nlre--nat-cls-fill))
          (let* ((n (length string))
                 (limit (if max-end (max 0 (min n max-end)) n)))
            (if (>= limit n) t
              (let ((result (nlre--nat-run entry string (or start 0) limit nil n)))
                (cond
                 ((eq result t) t)
                 ((null result) nil)
                 ((> (+ (aref nlre--nat-caps 0) width) limit)
                  (setq nlre--cap-refused t)
                  nil)
                 (t (nlre--nat-publish (cdr entry) 0)))))))))))

(defun nlre--nat-sm-cls (regexp string start max-end)
  "`string-match' for class programs.  Return t when declined."
  (if nlre--cap-track
      (nlre--nat-sm-cls-window regexp string start max-end)
    (let ((fold (and case-fold-search t)))
      (if (or search-spaces-regexp
              (and fold (nlre--search-translate-table regexp string)))
          t
        (let ((entry (nlre--nat-program-cls regexp fold)))
          (if (or (null entry)
                  (and (nlre--boundary-properties-p string)
                       (not (nlre--nat-string-properties-safe-p (car entry) string)))
                  (< (length nlre--nat-caps) 460))
              (if entry (nlre--nat-props-sm-cls entry string start max-end) t)
            ;; A string subject has its own properties; the buffer's narrowing
            ;; and unfinished propertizer do not govern its syntax reads.
            (let* ((n (progn
                        (unless (nlre--nat-property-independent-p (car entry))
                          (nlre--nat-cls-fill))
                        (length string)))
                   (r (nlre--nat-run entry string (or start 0)
                                     (if max-end (max 0 (min n max-end)) n) nil n)))
              (cond ((eq r t) t)
                    ((null r) nil)
                    (t (nlre--nat-publish (cdr entry) 0))))))))))

(defvar nlre--nat-category-ascii nil
  "Table, write epoch and 128 live category-set objects for the native VM.")

(defvar nlre--nat-category-leaf nil
  "[TABLE EPOCH ASCII-SETS WIDE-SETS] owned by the native search leaf.
The leaf refills it in place when the table or the write epoch differs.")

(defmacro nlre--nat-category-ensure (entry)
  "Inline category setup into the already compiled matcher entry points.
The ASCII memo retains set objects, so raw bool-vector mutations stay live."
  `(when (>= (aref (car ,entry) 9) 64)
       (unless nlre--nat-category-leaf
         (setq nlre--nat-category-leaf
               (vector nil -1 (make-vector 128 nil) (make-vector #xa000 nil))))
       (when (< (length nlre--nat-caps) 465)
	 (setq nlre--nat-caps
               (vconcat nlre--nat-caps (make-vector (- 465 (length nlre--nat-caps)) -1))))
       (let* ((table (category-table)) (epoch (nlre--ct-epoch))
              (memo nlre--nat-category-ascii))
	 (unless (and memo (= (length memo) 4) (eq table (aref memo 0)) (= epoch (aref memo 1)))
           (let ((sets (make-vector 128 nil)) (c 0))
             (while (< c 128)
               (aset sets c (aref table c))
               (setq c (1+ c)))
             (setq memo (vector table epoch sets (nlre--category-bmp-sets table))
                   nlre--nat-category-ascii memo)))
	 (aset nlre--nat-caps 461 table)
	 (aset nlre--nat-caps 462 (aref memo 2))
	 (aset nlre--nat-caps 463 (aref memo 3))
	 ;; The public entry has already prepared the live canon. Use the
	 ;; epoch-aware reader rather than repeating generic char-table checks
	 ;; for every match. Nil denotes the verified built-in translation.
	 (aset nlre--nat-caps 464
               (when (/= 0 (logand (aref (car ,entry) 8) 4))
                 (let ((translation
                        (if (and nlre--have-function-epoch
                                 (eq nelisp--current-buffer nlre--translate-memo-buffer)
                                 (eq nelisp-casetab--epoch nlre--translate-memo-epoch)
                                 (eq (nelisp--function-epoch) nlre--translate-memo-function-epoch))
                            nlre--translate-memo
                          (nlre--current-translate-table))))
                   (if translation (aref translation 0)
                     (or (and (boundp 'nelisp-casetab--builtin-canon)
                              nelisp-casetab--builtin-canon)
                         (char-table-extra-slot (current-case-table) 1)))))))
       t))

(defun nlre--nat-category-prime (regexp fold)
  "Cache the general program for category run REGEXP under FOLD.
The direct search leaf publishes that program and fills its category words."
  (let ((general (nlre--nat-program-syn regexp fold)))
    (when general (nlre--nat-unspill) (nlre--nat-category-ensure general))))

(defun nlre--nat-run (entry string start limit anchored n &optional buffer-hint)
  "Run ENTRY on STRING, or a buffer subject with BUFFER-HINT non-nil.
Return t (declined), nil (no match) or the packed span."
  (nlre--nat-unspill)
  ;; Keep category-only locals out of the common entry frames.
  ;; Negative flags also mark a prepared context for a string subject.
  (when (nlre--nat-category-ensure entry)
    (setq buffer-hint t))
  (let ((flags (+ (* 2 n) (if anchored 1 0))))
    (nelisp--rx-exec (car entry) string start limit
                     (if buffer-hint (- -1 flags) flags)
                     nlre--nat-caps
                     (or nlre--nat-scratch
                         (setq nlre--nat-scratch (make-string 3200000 0))))))

(defun nlre--nat-run-buffer (entry buffer text start limit anchored)
  "Run ENTRY on BUFFER's TEXT, using its cached char/byte position.
A negative LIMIT encodes a backward search bound as (- -1 BOUND)."
  (let ((n (aref buffer 14)))
    (if (> (length nlre--nat-caps) 460)
        (let ((scratch (or nlre--nat-scratch
                           (setq nlre--nat-scratch (make-string 3200000 0)))))
          ;; Negative flags opt in to the buffer hint. The matcher does not
          ;; call Lisp, and the slot is cleared on either result.
          (nlre--nat-unspill)
          (aset nlre--nat-caps 460 buffer)
          (let ((answer (if (>= (aref (car entry) 9) 64)
                            (nlre--nat-run entry text start limit anchored n t)
                          (nelisp--rx-exec
                           (car entry) text start limit
                           (- -1 (+ (* 2 n) (if anchored 1 0)))
                           nlre--nat-caps scratch))))
            (unless (and (>= (length nlre--nat-caps) nelisp-rx-capture-length)
                       (eq (aref nlre--nat-caps (1- nelisp-rx-capture-length)) 1))
            (aset nlre--nat-caps 460 -1))
            answer))
      (nlre--nat-run entry text start limit anchored n))))

(defun nlre--nat-run-properties
    (entry subject start limit flags &optional text buffer)
  "Run ENTRY on SUBJECT with the live syntax properties, without a Lisp callback.
FLAGS is the positive native flag word.  A direct buffer SUBJECT passes its
text snapshot TEXT and BUFFER; a category context also selects the buffer hint.
Return t (declined), nil (no match) or the packed span."
  (nlre--nat-unspill)
  (let* ((ensured (nlre--nat-category-ensure entry))
         (caps nlre--nat-caps)
         (owned
          (and (/= 0 (logand (aref (car entry) 8) 48))
               (vectorp (nlre--nat-prepare-syntax-subject
                         (or text subject)
                         (or buffer (and ensured (vectorp (aref caps 460))
                                         (aref caps 460)))
                         nlre--nat-cls-key))))
         (answer (nelisp--rx-exec (car entry) subject start limit
                                  (if (or buffer ensured) (- -1 flags) flags)
                                  caps
                                  (or nlre--nat-scratch
                                      (setq nlre--nat-scratch
                                            (make-string 3200000 0))))))
    (when (and owned (vectorp (aref caps nelisp-rx-context-syntax-state-slot)))
      (aset caps nelisp-rx-context-syntax-state-slot -1)
      (aset nlre--nat-syntax-state 0 nil)
      (aset nlre--nat-syntax-state 3 nil)
      (aset nlre--nat-syntax-state nlre--nat-syntax-default-slot nil))
    answer))

(defun nlre--nat-run-start (entry string start limit n)
  "Run plain ENTRY from `nlre--nat-program', without exporting captures.
That cache declines category programs before publication. Prepared category
programs use `nlre--nat-run' with their live context instead."
  (nelisp--rx-exec (car entry) string start limit (* 2 n) nil
                   (or nlre--nat-scratch
                       (setq nlre--nat-scratch (make-string 3200000 0)))))

;; Property route.  r151 declined to Lisp whenever a syntax-table property
;; predicate failed; these helpers are entered only from those decline arms.
;; Each returns t (still declined), nil (no match) or the packed result, and
;; the searches r151 accepted never reach them.
(defun nlre--nat-props-run (entry string start limit n)
  "Decline arm for a string subject: run ENTRY over STRING's syntax properties."
  (if (nlre--nat-inline-properties-ready-p (car entry) nil string)
      (progn
        (unless (= 0 (logand (aref (car entry) 8) 48)) (nlre--nat-cls-fill))
        (nlre--nat-run-properties entry string start limit (* 2 n)))
    t))

(defconst nlre--nat-rootless (vector nil nil nil nil nil nil nil nil nil t)
  "Stands for a buffer without property tree, so that a context is built.")

(defvar nlre--nat-asked nil
  "Buffer position whose syntax the last pending native run asked for.")

(defun nlre--nat-pending-run (entry buffer start limit anchored)
  "Run ENTRY on BUFFER while part of it is still to be propertized.
Return `pending' when the matcher needed syntax at or beyond
`syntax-propertize--done' (then `nlre--nat-asked' says where), t when this
route does not apply, else nil (no match) or the packed span."
  (let ((program (car entry))
        (done syntax-propertize--done))
    (if (not (and syntax-propertize-function (integerp done)
                  parse-sexp-lookup-properties
                  (not (= 0 (logand (aref program 8) 48)))
                  (= 0 (logand (aref program 9) 64))
                  (>= (length nlre--nat-caps) nelisp-rx-context-length)
                  (not (and (boundp 'char-property-alias-alist)
                            (assq 'syntax-table char-property-alias-alist)))
                  ;; Slot 6 of the buffer record holds the overlays.
                  (null (aref nelisp--current-buffer 6))))
        t
      (nlre--nat-cls-fill)
      (nlre--nat-prepare-syntax-subject
       nil (if (aref buffer 9) buffer nlre--nat-rootless) nlre--nat-cls-key)
      (aset nlre--nat-syntax-state 7 (1- done))
      (aset nlre--nat-syntax-state 8 nil)
      (let ((answer (nelisp--rx-exec
                     program buffer start limit (if anchored -2 -1) nlre--nat-caps
                     (or nlre--nat-scratch
                         (setq nlre--nat-scratch (make-string 3200000 0)))))
            (asked (aref nlre--nat-syntax-state 8)))
        (aset nlre--nat-syntax-state 7 nlre--nat-syntax-no-limit)
        (aset nlre--nat-caps nelisp-rx-context-syntax-state-slot -1)
        (aset nlre--nat-syntax-state 0 nil)
        (aset nlre--nat-syntax-state 3 nil)
        (aset nlre--nat-syntax-state nlre--nat-syntax-default-slot nil)
        (if (not asked) answer
          (setq nlre--nat-asked (1+ asked))
          'pending)))))

(defun nlre--nat-props-run-buffer (entry buffer text start limit anchored &optional end)
  "Decline arm for a buffer subject; END is the search end position, or nil."
  (if (and (if syntax-propertize-function
               (and (integerp syntax-propertize--done)
                    (>= syntax-propertize--done limit))
             t)
           (nlre--nat-inline-properties-ready-p (car entry) end))
      (progn
        (unless (= 0 (logand (aref (car entry) 8) 48)) (nlre--nat-cls-fill))
        (nlre--nat-run-properties entry buffer start limit (if anchored 1 0) text buffer))
    ;; A backward search (negative LIMIT) reads nothing past its start, which
    ;; the caller has propertized; anything else declines.
    (if (< limit 0)
        (let ((answer (nlre--nat-pending-run entry buffer start limit anchored)))
          (if (eq answer 'pending) t answer))
      t)))

(defun nlre--nat-props-sm-cls (entry string start max-end &optional width)
  "Decline arm of `nlre--nat-sm-cls', and with WIDTH of `nlre--nat-sm-cls-window'."
  (let* ((n (length string))
         (limit (if max-end (max 0 (min n max-end)) n)))
    (if (and width (>= limit n)) t
      (let ((result (nlre--nat-props-run entry string (or start 0) limit n)))
        (cond
         ((eq result t) t)
         ((null result) nil)
         ((and width (> (+ (aref nlre--nat-caps 0) width) limit))
          (setq nlre--cap-refused t)
          nil)
         (t (nlre--nat-publish (cdr entry) 0)))))))

(defun nlre--nat-publish (ng offset)
  "Store the captures the native matcher left in `nlre--nat-caps' as
`nlre--last-caps'; return the match start.  (The unsupported division opcode
keeps this off the packed result.)"
  (let* ((s (aref nlre--nat-caps 0)) (e (aref nlre--nat-caps 1)))
    (if (= ng 1)
        (setq nlre--last-caps (vector (cons (+ s offset) (+ e offset))))
      (let ((v (make-vector ng nil)) (caps nlre--nat-caps) (g 1))
        (aset v 0 (cons (+ s offset) (+ e offset)))
        (while (< g ng)
          (let ((a (aref caps (* 2 g))))
            (when (>= a 0)
              (aset v g (cons (+ a offset) (+ (aref caps (1+ (* 2 g))) offset)))))
          (setq g (1+ g)))
        (setq nlre--last-caps v)))
    (+ s offset)))

(defsubst nlre--category-string-char (string index unibyte)
  (let ((character (aref string index)))
    (if (and (>= character 128) unibyte)
        (+ #x3fff00 character)
      character)))

(defun nlre--category-string-run (category negated quantifier string start limit inhibit-modify)
  "Find a standalone category match using the selected buffer's live table.
QUANTIFIER is nil for a single character or one of ?+, ?* and ?\?."
  (let ((table (category-table)) (pos start)
        (unibyte (not (multibyte-string-p string)))
        (required (or (null quantifier) (eq quantifier ?+))))
    (when required
      (while (and (< pos limit)
                  (let ((character (nlre--category-string-char string pos unibyte)))
                    (or (eq (aref (aref table character) category) negated)
                        ;; GNU's first-byte map uses the Latin-1 entry,
                        ;; while its consumer reads the raw-byte entry.
                        ;; Multibyte lead bytes remain conservative hits.
                        (and unibyte
                             (let ((byte (aref string pos)))
                               (and (>= byte 128) (not (<= 192 byte 248))
                                    (eq (aref (aref table byte) category) negated))))
                        (and (<= character #x212a) case-fold-search
                             (not (nlre--category-start-p character category negated table nil))))))
        (setq pos (1+ pos))))
    (when (and (<= pos limit) (or (not required) (< pos limit)))
      (unless inhibit-modify
        (let ((end (if required (1+ pos) pos)))
          (if (eq quantifier ?\?)
              (when (and (< end limit)
                         (not (eq (aref (aref table (nlre--category-string-char string end unibyte)) category) negated)))
                (setq end (1+ end)))
            (when quantifier
              (while (and (< end limit)
                          (not (eq (aref (aref table (nlre--category-string-char string end unibyte)) category) negated)))
                (setq end (1+ end)))))
          (setq nlre--last-caps
                (if (< end #x40000000)
                    (logior (ash pos 31) end)
                  (vector (cons pos end))))))
      pos)))

(defun nlre--nat-sm-assertions (regexp string start max-end fold inhibit-modify)
  "Run a prepared category program or native syntax assertion, or decline."
  (if (and (or (= (length regexp) 3)
               (and (= (length regexp) 4) (memq (aref regexp 3) '(?+ ?* ?\?))))
           (eq (aref regexp 0) ?\\)
           (memq (aref regexp 1) '(?c ?C)) (<= 32 (aref regexp 2) 126)
           (fboundp 'category-table))
      ;; Category membership uses the original character.  Only candidate
      ;; selection for a required category uses the folded fastmap.
      (nlre--category-string-run
       (aref regexp 2) (eq (aref regexp 1) ?C)
       (and (= (length regexp) 4) (aref regexp 3)) string (or start 0)
       (if max-end (max 0 (min (length string) max-end)) (length string))
       inhibit-modify)
  (let ((entry (nlre--nat-cache-entry
                regexp (if fold nlre--nat-sprogs-fold nlre--nat-sprogs)
                fold nil t nil)))
    (if (null entry) t
      (let* ((n (length string))
             (limit (if max-end (max 0 (min n max-end)) n))
             (result
              (if (and (boundp 'parse-sexp-lookup-properties)
                       parse-sexp-lookup-properties
                       (text-property-not-all 0 n 'syntax-table nil string)
                       (not (nlre--nat-string-properties-safe-p (car entry) string)))
                  (nlre--nat-props-run entry string (or start 0) limit n)
                (when (/= 0 (logand (aref (car entry) 8) 16))
                  (nlre--nat-syn-ensure))
                (nlre--nat-run entry string (or start 0) limit nil n))))
        (cond ((not (integerp result)) result)
              (inhibit-modify (ash result -31))
              ((= (cdr entry) 1)
               (unless (eq nlre--last-caps result)
                 (setq nlre--last-caps result))
               ;; A publication watcher may overwrite the scratch registers.
               (ash result -31))
              (t (nlre--nat-publish (cdr entry) 0))))))))

(defun nlre--nat-reuse-buffer-program (regexp table fold)
  "Fill a miss in plain string TABLE from a compatible buffer program."
  ;; A buffer search can fall back to a string window after trying several
  ;; native routes. Only programs independent of assertions, class opcodes
  ;; and syntax bitmaps can be shared.
  (let* ((cached (gethash regexp (if fold nlre--nat-sprogs-fold nlre--nat-sprogs)))
         (answer (and cached (aref cached 2))))
    (when (and answer (= 0 (logand (aref (car answer) 8) 112)))
      (let* ((key (aref cached 1))
             (entry (vector table key answer)))
        (when (>= (hash-table-count table) 2000) (clrhash table))
        (puthash key entry table)
        (setq nlre--nat-last entry)
        entry))))

(defun nlre--nat-sm (regexp string start max-end inhibit-modify fold &optional public)
  "Run a plain native string match, returning t if the engine declines.
INHIBIT-MODIFY requests only the start and leaves the registers untouched.
PUBLIC enables live syntax assertions and packed whole-match results."
  (if (or search-spaces-regexp nlre--cap-track
          (and fold
               (not (and nlre--have-function-epoch
                         (null nlre--translate-memo)
                         (eq nelisp--current-buffer nlre--translate-memo-buffer)
                         (eq nelisp-casetab--epoch nlre--translate-memo-epoch)
                         (eq (nelisp--function-epoch) nlre--translate-memo-function-epoch)))
               (nlre--search-translate-table regexp string)))
      t
    (let* ((last (if fold nlre--nat-string-last-fold nlre--nat-string-last))
           ;; Check against the private snapshot, including when REGEXP
           ;; is the same Lisp object that populated this cache entry.
           (entry (if (and last (equal regexp (aref last 1)))
                      (aref last 2)
                    (let* ((table (if fold nlre--nat-progs-fold nlre--nat-progs))
                           (cached (or (gethash regexp table)
                                       (and (not public)
                                            (nlre--nat-reuse-buffer-program regexp table fold))
                                       (progn
                                         (nlre--nat-cache-entry regexp table fold nil nil nil t)
                                         nlre--nat-last))))
                      (if fold
                          (setq nlre--nat-string-last-fold cached)
                        (setq nlre--nat-string-last cached))
                      (aref cached 2)))))
      (if (null entry)
          (if public
              (nlre--nat-sm-assertions regexp string start max-end fold inhibit-modify)
            t)
        (let* ((n (length string))
               (limit (if max-end (max 0 (min n max-end)) n))
               (result (nelisp--rx-exec
                        (car entry) string (or start 0) limit (* 2 n)
                        (unless inhibit-modify nlre--nat-caps)
                        (or nlre--nat-scratch
                            (setq nlre--nat-scratch (make-string 3200000 0))))))
          (cond
           (inhibit-modify result)
           ((integerp result)
            (if (and public (= (cdr entry) 1))
                ;; Read the scratch start before publication runs watchers.
                (let ((position (aref nlre--nat-caps 0)))
                  (unless (eq nlre--last-caps result)
                    (setq nlre--last-caps result))
                  position)
              (nlre--nat-publish (cdr entry) 0)))
           (t result)))))))

(defun nlre--nat-buffer-text (b &optional eager)
  "The memoized whole text of buffer B (an unnarrowed buffer), or nil.
EAGER allows materializing the text on the first search.
Slots follow `nelisp-buffer': 11 tick, 15 text memo."
  (let ((tc (aref b 15)))
    (if (and tc (= (car tc) (aref b 11)))
        (cdr tc)
      ;; Rebuild the memo only for a buffer that did not change since the
      ;; previous search, so an edit-search loop keeps the windowed search.
      (let ((seen nlre--nat-seen) (tick (aref b 11)))
        (if (or eager (and seen (eq (car seen) b) (= (cdr seen) tick)))
            (nelisp-buffer-string b)
          (setq nlre--nat-seen (cons b tick))
          nil)))))

(defvar nlre--nat-buffer-text-function #'nlre--nat-buffer-text)

(defun nlre--nat-searchable-text (buffer regexp &optional mode)
  "Return a live gap subject, sharing a stable text memo.
MODE is an entry, a broad-scan program, or :probe to forbid a new memo."
  (and (or (not case-fold-search)
           (and (null nlre--translate-memo)
                (eq buffer nlre--translate-memo-buffer)
                (eq nelisp-casetab--epoch nlre--translate-memo-epoch)
                nlre--have-function-epoch
                (eq (nelisp--function-epoch) nlre--translate-memo-function-epoch))
           (let ((table (nlre--current-translate-table)))
             (when table (nlre--nat-canon-prepare regexp))
             (or (null table)
                 (and (aref table 3) (null search-spaces-regexp)
                      (= (length regexp) (string-bytes regexp))
                      ;; Buffer slots 3/18 are the byte-kind and byte count.
                      ;; An empty stand-in string would incorrectly admit a
                      ;; custom canon that agrees only on ASCII.
                      (if (aref buffer 3) (aref table 6)
                        (= (aref buffer 14) (aref buffer 18)))))))
       ;; A following syntax scan can share the same text memo. Build it
       ;; only after a repeated search at the same content tick. Properties
       ;; remain live on BUFFER and are checked by `nlre--nat-entry-ready'.
       (let ((memo (aref buffer 15)))
         (if (and memo (= (car memo) (aref buffer 11)))
             (cdr memo)
           (if (or (eq mode :probe)
                   (and (aref buffer 9)
                        (bound-and-true-p parse-sexp-lookup-properties)
                        ;; Prepared entries already identify syntax reads.
                        (if mode
                            (/= 0 (logand (aref (if (consp mode) (car mode) mode) 8) 48))
                          t)))
               buffer
             (or (funcall nlre--nat-buffer-text-function buffer
                          (and (stringp mode)
                               (= (aref mode (* 4 nlre--nat-header)) 5)))
                 buffer))))))

(defun nlre--nat-forward-text (buffer regexp entry point limit)
  "Return native subject text over POINT through LIMIT."
  (when (>= limit point)
    ;; A broad leading-BOL scan can share one snapshot before walking lines.
    ;; Pass the existing program as the hint; do the opcode test only on a
    ;; memo miss. Narrow searches and anchored probes retain the lazy path.
    (nlre--nat-searchable-text
     buffer regexp
     (if (>= (- limit point) (* 16 nlre--window-first)) (car entry) entry))))

(defvar nlre--nat-window-width-memo nil
  "Width of the most recently checked native program, keyed by program identity.")

(defun nlre--nat-window-width (program)
  "Return the width of a program containing only ASCII literals and saves."
  (let ((memo nlre--nat-window-width-memo))
    (if (eq program (car memo)) (cdr memo)
      (let* ((pc (* 4 nlre--nat-header)) (op (aref program pc)) (width 0))
        (while (or (= op 2) (= op 9) (and (= op 1) (< (aref program (+ pc 4)) 128)))
          (unless (= op 9) (setq width (1+ width)))
          (setq pc (+ pc (if (= op 2) 12 8)) op (aref program pc)))
        (let ((answer (and (= op 0) (> width 0) width)))
          (setq nlre--nat-window-width-memo (cons program answer))
          answer)))))

(defun nlre--nat-bsearch-fixed-window (entry buffer point limit regexp noerror &optional literal)
  "Search deferred buffer text through the existing fixed-width window route.
LITERAL keeps unsupported literal programs on their original fallback;
other programs may use bounded regexp windows."
  (let ((width (nlre--nat-window-width (car entry))))
    (if (null width)
        (if literal t (nlre--nat-bsearch-deferred entry buffer point limit regexp noerror))
      (if (or (> point limit)
              (and case-fold-search (nlre--current-translate-table)))
          t
        (let ((start point) (end point) result)
          (while (and (null result) (<= (+ start width) limit))
            (setq end (min limit (+ start width nlre--window-first)))
            (let ((text (buffer-substring-no-properties start end))
                  (length (- end start)))
              (setq result (nlre--nat-run entry text 0 length nil length)))
            (unless result (setq start (1+ (- end width)))))
          (cond
           ((eq result t) t)
           (result
            (let ((next (+ start (aref nlre--nat-caps 1))))
              (unless inhibit-changing-match-data
                (nlre--nat-publish (cdr entry) start)
                (setq nlre--last-buffer buffer))
              (setq nlre--nat-seen nil)
              (aset buffer 12 (unless (= next (1+ (aref buffer 13))) next))
              next))
           ((null noerror) (signal 'search-failed (list regexp)))
           ((eq noerror t) nil)
           (t (aset buffer 12 (unless (= limit (1+ (aref buffer 13))) limit)) nil)))))))

(defun nlre--nat-bsearch-window (entry buffer point limit regexp noerror &optional literal)
  "Dispatch deferred text using the cached width of ENTRY.
The general compiler handles this small hot entry. Initial width analysis
and fixed-width loops remain in the ordinary Lisp provider."
  (if (and (eq (car entry) (car nlre--nat-window-width-memo))
           (null (cdr nlre--nat-window-width-memo)))
      (if literal t
        (nlre--nat-bsearch-deferred entry buffer point limit regexp noerror))
    (nlre--nat-bsearch-fixed-window entry buffer point limit regexp noerror literal)))

(defun nlre--nat-line-local-node-p (node)
  "Prove NODE cannot consume a newline or observe absolute string bounds."
  (let ((tag (car node)))
    (cond
     ((eq tag :lit) (/= (nth 1 node) ?\n))
     ((memq tag '(:any :bol :eol)) t)
     ((eq tag :set)
      (and (not (member "space" (nth 3 node)))
           (not (member "word" (nth 3 node)))
           (not (nlre--set-node-match node ?\n nil))))
     ((eq tag :seq)
      (let ((children (nth 1 node)) (safe t))
        (while (and children safe)
          (setq safe (nlre--nat-line-local-node-p (pop children))))
        safe))
     ((eq tag :alt)
      (let ((branches (nth 1 node)) (safe t))
        (while (and branches safe)
          (setq safe (nlre--nat-line-local-node-p (list :seq (pop branches)))))
        safe))
     ((eq tag :group) (nlre--nat-line-local-node-p (nth 2 node)))
     ((memq tag '(:star :plus :opt :lazystar :lazyplus :lazyopt :bounded))
      (nlre--nat-line-local-node-p (nth 1 node)))
     (t nil))))

(defvar nlre--nat-line-local-cache (make-hash-table :test 'eq)
  "Line-local proofs, computed only for programs needing deferred buffer text.")

(defun nlre--nat-line-local-program-p (entry regexp)
  "Lazily prove ENTRY cannot cross a line boundary in REGEXP."
  (let* ((program (car entry))
         (cached (gethash program nlre--nat-line-local-cache 'unknown)))
    (if (eq cached 'unknown)
        (let* ((nlre--fold nil) (nlre--translate-table nil)
               (tree (nlre--parse-tree regexp nil))
               (safe (nlre--nat-line-local-node-p (aref tree 4))))
          (when (>= (hash-table-count nlre--nat-line-local-cache) 2000)
            (clrhash nlre--nat-line-local-cache))
          (puthash program safe nlre--nat-line-local-cache)
          safe)
      cached)))

(defun nlre--nat-bsearch-lines (entry buffer start limit regexp noerror)
  "Search deferred text in complete-line windows, or return t to decline.
ENTRY is proved not to consume a newline or observe absolute bounds. A
window ending at a newline therefore contains every possible match from
its starts, including greedy alternatives. Never copy a long whole line."
  (catch 'nlre--line-window-answer
    (let ((point start) (pmax (1+ (aref buffer 14))))
      (while (<= point limit)
        (let* ((ceiling (min limit (+ point (* nlre--window-first nlre--window-growth))))
               (end (nelisp--gb-find-char
                     buffer ?\n (1- (min ceiling (+ point nlre--window-first)))
                     (min (aref buffer 14) ceiling) 1)))
          (when (< end 0)
            (if (= ceiling limit) (setq end (1- limit))
              (throw 'nlre--line-window-answer t)))
          (setq end (1+ end))
          (let* ((base (max 1 (1- point)))
                 (context (min pmax (1+ end)))
                 (view (nelisp--gb-substring buffer (1- base) (1- context)))
                 (result (nlre--nat-run entry view (- point base) (- end base)
                                       nil (- context base))))
            (when (eq result t) (throw 'nlre--line-window-answer t))
            (when result
              ;; Publication can call variable watchers: keep the endpoint first.
              (let ((next (+ base (aref nlre--nat-caps 1))))
                (unless inhibit-changing-match-data
                  (if (and (= (cdr entry) 1) (< next #x40000000))
                      (setq nlre--last-caps (+ result (* base #x80000001)))
                    (nlre--nat-publish (cdr entry) base))
                  (setq nlre--last-buffer buffer))
                (aset buffer 12 (unless (= next (1+ (aref buffer 13))) next))
                (throw 'nlre--line-window-answer next))))
          (setq point (1+ end))))
      (cond ((null noerror) (signal 'search-failed (list regexp)))
            ((eq noerror t) nil)
            (t (aset buffer 12 (unless (= limit (1+ (aref buffer 13))) limit)) nil)))))

(defvar nlre--nat-window-bounds-cache (make-hash-table :test 'eq)
  "Absolute-boundary checks, computed only for deferred short windows.")

(defun nlre--nat-bsearch-deferred (entry buffer point limit regexp noerror)
  "Search a deferred regexp using bounded text, or return t to decline.
Only the memo-free window entry calls this function, keeping its guards
and dependencies out of the shared current-memo entry."
  ;; Bind native temporaries before calls so their reads stay lexical.
  (let (program cached safe base context view result next gap store size)
    (if (or (> point limit) (> (logand (aref (car entry) 8) 48) 0)
            (and case-fold-search (nlre--current-translate-table)))
        t
      (cond
       ((and (<= (- limit point) (* nlre--window-first nlre--window-growth))
             (progn
               (setq program (car entry)
                     cached (gethash program nlre--nat-window-bounds-cache 'unknown))
               (if (eq cached 'unknown)
                   (progn
                     (setq safe (and (not (string-search "\\`" regexp))
                                     (not (string-search "\\'" regexp))))
                     (when (>= (hash-table-count nlre--nat-window-bounds-cache) 2000)
                       (clrhash nlre--nat-window-bounds-cache))
                     (puthash program safe nlre--nat-window-bounds-cache)
                     safe)
                 cached)))
        (setq base (max 1 (1- point))
              context (min (1+ (aref buffer 14)) (1+ limit)))
        (when (= (aref buffer 14) (aref buffer 18))
          (setq gap (1+ (aref buffer 13)))
          (cond
           ((<= context gap) (setq base 1 view (aref buffer 2)))
           ((>= base (1- gap))
            (setq store (aref buffer 2)
                  size (- (length store) (aref buffer 18)))
            ;; Native matching calls no Lisp. Borrow the last unused gap
            ;; byte for its one-character context without changing text/tick.
            (when (and (> size 0) (or (< base gap) (= gap 1)))
              (aset store (+ (- gap 2) size)
                    ;; Absolute and syntax-sensitive assertions declined
                    ;; above; newline also supplies BOL at logical start.
                    (if (= gap 1) ?\n (aref store (- gap 2)))))
            (setq base (- 1 size) view store))))
        (unless view
          (setq view (nelisp--gb-substring buffer (1- base) (1- context))))
        (setq result (nlre--nat-run entry view (- point base) (- limit base)
                                    nil (- context base)))
        (cond
         ((eq result t) t)
         (result
          (setq next (+ base (aref nlre--nat-caps 1)))
          (unless inhibit-changing-match-data
            (if (and (= (cdr entry) 1) (< next #x40000000))
                (setq nlre--last-caps (+ result (* base #x80000001)))
              (nlre--nat-publish (cdr entry) base))
            (setq nlre--last-buffer buffer))
          (aset buffer 12 (unless (= next (1+ (aref buffer 13))) next))
          next)
         ((null noerror) (signal 'search-failed (list regexp)))
         ((eq noerror t) nil)
         (t (aset buffer 12 (unless (= limit (1+ (aref buffer 13))) limit)) nil)))
       ((nlre--nat-line-local-program-p entry regexp)
        (nlre--nat-bsearch-lines entry buffer point limit regexp noerror))
       (t t)))))

(defvar nlre--nat-narrow-memo nil
  "Vector [BUFFER TICK START END TEXT]: the last narrowed region copied.")

(defvar nlre--nat-narrow-seen nil
  "Vector [BUFFER TICK START END] of the last large narrowed region searched.")

(defun nlre--nat-narrow-release ()
  "Drop the region copy when its buffer is killed; run by `kill-buffer-hook'.
`kill-buffer-hook' calls it with the current buffer about to be killed."
  (let ((dead nelisp--current-buffer))
    (when (and nlre--nat-narrow-memo (eq (aref nlre--nat-narrow-memo 0) dead))
      (setq nlre--nat-narrow-memo nil))
    (when (and nlre--nat-narrow-seen (eq (aref nlre--nat-narrow-seen 0) dead))
      (setq nlre--nat-narrow-seen nil))
    (when (eq (aref nlre--nat-narrow-lines 0) dead)
      (aset nlre--nat-narrow-lines 0 nil))))

(defun nlre--nat-narrow-text (b distance)
  "Return the text of narrowed buffer B's accessible region, or nil.
The copy is keyed by buffer, content tick and both narrowing bounds, so any
edit or narrowing change drops it.  A region over 4096 characters is copied
at once only when the search covers more than `nlre--window-first' characters
(where the Lisp windows would cost far more than the copy) and the region is
at most 64 times that distance, or when it covers more than 2048 characters,
which could exhaust the Lisp matcher's recursion; otherwise only for a repeated
search at the
same tick and bounds, so an edit-search loop never copies a large region
once per search.  DISTANCE is how far the search may travel."
  (let* ((start (or (aref b 7) 1))
         (end (or (aref b 8) (1+ (aref b 14))))
         (tick (aref b 11))
         (memo nlre--nat-narrow-memo))
    (if (and memo (eq (aref memo 0) b) (= (aref memo 1) tick)
             (= (aref memo 2) start) (= (aref memo 3) end))
        (aref memo 4)
      (let ((seen nlre--nat-narrow-seen))
        (if (or (<= (- end start) 4096)
                (and (> distance 256)
                     (or (> distance 2048) (<= (- end start) (* 64 distance))))
                (and seen (eq (aref seen 0) b) (= (aref seen 1) tick)
                     (= (aref seen 2) start) (= (aref seen 3) end)))
            (let ((text (nelisp--gb-substring b (1- start) (1- end))))
              (setq nlre--nat-narrow-memo (vector b tick start end text))
              text)
          (setq nlre--nat-narrow-seen (vector b tick start end))
          nil)))))

(defun nlre--nat-narrow-fold-ok (buffer regexp)
  "True when the native matcher may fold case for REGEXP in BUFFER."
  (or (not case-fold-search)
      (and (null nlre--translate-memo)
           (eq buffer nlre--translate-memo-buffer)
           (eq nelisp-casetab--epoch nlre--translate-memo-epoch)
           nlre--have-function-epoch
           (eq (nelisp--function-epoch) nlre--translate-memo-function-epoch))
      (let ((table (nlre--current-translate-table)))
        (or (null table)
            (and (aref table 3) (null search-spaces-regexp)
                 (= (length regexp) (string-bytes regexp))
                 (if (aref buffer 3) (aref table 6)
                   (= (aref buffer 14) (aref buffer 18))))))))

(defun nlre--nat-run-region (entry buffer text start limit n &optional anchored)
  "Run ENTRY on the region TEXT of BUFFER, whose length is N.
START and LIMIT are region indexes; a negative LIMIT encodes a backward bound."
  (if (> (length nlre--nat-caps) 460)
      (let ((scratch (or nlre--nat-scratch
                         (setq nlre--nat-scratch (make-string 3200000 0)))))
        (nlre--nat-unspill)
        (aset nlre--nat-caps 460 buffer)
        (let ((answer (if (>= (aref (car entry) 9) 64)
                          (nlre--nat-run entry text start limit anchored n t)
                        (nelisp--rx-exec (car entry) text start limit
                                         (- -1 (+ (* 2 n) (if anchored 1 0)))
                                         nlre--nat-caps scratch))))
          (unless (and (>= (length nlre--nat-caps) nelisp-rx-capture-length)
                       (eq (aref nlre--nat-caps (1- nelisp-rx-capture-length)) 1))
            (aset nlre--nat-caps 460 -1))
          answer))
    (nlre--nat-run entry text start limit anchored n)))

(defun nlre--nat-bsearch-narrow (entry b regexp bound noerror)
  "Native forward search of ENTRY in narrowed buffer B; t when declined.
GNU treats the region's edges as the ends of the text, so the matcher runs on
a memoized copy of the region and positions are shifted by its start."
  (let* ((blen (aref b 13))
         (pt (or (aref b 12) (1+ blen)))
         (end (or (aref b 8) (1+ (aref b 14))))
         (lim (if bound (min bound end) end))
         (base (or (aref b 7) 1))
         (syntax-bits (logand (aref (car entry) 8) 48)))
    (cond
     ((and (not (eq syntax-bits 0))
           syntax-propertize-function
           (< syntax-propertize--done (point-max))
           parse-sexp-lookup-properties
           (not nlre--syntax-trying))
      'syntax)
     (t
    (if (or (> pt lim) (not (nlre--nat-narrow-fold-ok b regexp))
            (and (not (eq syntax-bits 0))
                 (not (nlre--nat-entry-ready entry lim (1- pt)))))
        t
      (let ((text (if (and (= base 1) (= end (1+ (aref b 14))))
                      b
                    (nlre--nat-narrow-text b (- lim pt)))))
        (if (null text) t
          (let ((result (nlre--nat-run-region entry b text (- pt base) (- lim base)
                                              (- end base))))
            (cond
             ((eq result t) t)
             (result
              (let ((next (+ base (aref nlre--nat-caps 1))))
                (unless inhibit-changing-match-data
                  (if (and (eq (cdr entry) 1) (< next #x40000000))
                      (setq nlre--last-caps (+ result (* base #x80000001)))
                    (nlre--nat-publish (cdr entry) base))
                  (setq nlre--last-buffer b))
                (aset b 12 (unless (= next (1+ blen)) next))
                next))
             ((null noerror) (signal 'search-failed (list regexp)))
             ((eq noerror t) nil)
             (t (aset b 12 (unless (= lim (1+ blen)) lim)) nil))))))))))

(defun nlre--nat-bsearch-back-narrow (entry b regexp limit noerror count)
  "Native backward search of ENTRY in narrowed buffer B; t when declined."
  (let* ((blen (aref b 13))
         (pt (or (aref b 12) (1+ blen)))
         (base (or (aref b 7) 1))
         (end (or (aref b 8) (1+ (aref b 14)))))
    (if (or (< pt limit) (not (nlre--nat-narrow-fold-ok b regexp))
            (and (/= 0 (logand (aref (car entry) 8) 48))
                 (not (nlre--nat-entry-ready entry nil (1- limit)))))
        t
      (let ((text (nlre--nat-narrow-text b (- pt limit))))
        (if (null text) t
          (let* ((n (- end base))
                 (cursor (- pt base))
                 (lower (- base limit 1))
                 (remaining count)
                 (r (nlre--nat-run-region entry b text cursor lower n)))
            (while (and r (not (eq r t)))
              (setq cursor (aref nlre--nat-caps 0)
                    remaining (1- remaining)
                    r (and (> remaining 0)
                           (nlre--nat-run-region entry b text cursor lower n))))
            (if (eq r t) t
              (when (< remaining count)
                (nlre--nat-publish (cdr entry) base)
                (setq nlre--last-buffer b))
              (cond
               ((= remaining 0)
                (let ((np (+ base cursor)))
                  (aset b 12 (if (= np (1+ blen)) nil np))
                  np))
               ((null noerror) (signal 'search-failed (list regexp)))
               ((eq noerror t) nil)
               (t (aset b 12 (if (= limit (1+ blen)) nil limit)) nil)))))))))

(defun nlre--nat-bsearch (regexp bound noerror literal)
  "Native forward search from point.  Return t when declined."
  (let ((b nelisp--current-buffer))
    (if (or (null b) (not (stringp regexp))
            (not (or (eq nlre--nat-layout t) (nlre--nat-layout-ok b)))
            ;; Narrowed buffers go through `nlre--nat-bsearch-late'.
            (aref b 7) (aref b 8)
            search-spaces-regexp
            ;; GNU checks the bound before compiling even a bad regexp.
            (and bound (or (not (integerp bound))
                           (< bound (or (aref b 12) (1+ (aref b 13)))))))
        t
      (let ((entry
             (cond
              (literal
               (and (> (length regexp) 0)
                    (nlre--nat-program regexp (and case-fold-search t) t)))
              ((> (length regexp) 4)
               (nlre--nat-program-syn regexp (and case-fold-search t)))
              (t
               (let ((size (length regexp)))
                 (cond
                  ((= size 0) nil)
                  ((and (= size 4) (eq (aref regexp 0) ?\\)
                        (memq (aref regexp 1) '(?c ?C)) (eq (aref regexp 3) ?+)
                        (<= 32 (aref regexp 2) 126) enable-multibyte-characters
                        (not nlre--cap-track))
                   'category-run)
                  (t (nlre--nat-program-syn regexp (and case-fold-search t)))))))))
        (cond
         ((null entry) t)
         ((eq entry 'category-run)
          ;; The direct leaf runs the general program: cache it for priming,
          ;; and prepare the category words it fills.
          (nlre--nat-category-prime regexp (and case-fold-search t))
          (let ((pmax (1+ (aref b 14))))
            (nlre--category-buffer-plus-cached regexp (or (aref b 12) (1+ (aref b 13)))
                                               (if bound (min bound pmax) pmax) noerror)))
         (t
          (let ((syntax-bits (logand (aref (car entry) 8) 48)))
            ;; Syntax is read while text is pending: propertize first.
            (if (and (not (eq syntax-bits 0))
                     syntax-propertize-function
                     (< syntax-propertize--done (point-max))
                     parse-sexp-lookup-properties
                     (not nlre--syntax-trying))
                'syntax
          (let* ((blen (aref b 13))
                 (pt (or (aref b 12) (1+ blen)))
                 (pmax (1+ (aref b 14)))
                 (lim (if bound (min bound pmax) pmax))
                 (text (nlre--nat-forward-text b regexp entry pt lim)))
            (if (null text)
                ;; Keep cold-window dependencies in the existing window entry.
                ;; The current-memo route retains its original call dependencies.
                (if (or (not literal) (> pt 1))
                    (nlre--nat-bsearch-window entry b pt lim regexp noerror literal)
                  t)
              (let ((r (if (and (not (eq syntax-bits 0))
                                parse-sexp-lookup-properties
                                (not (eq (logand syntax-bits 16) 0))
                                (not (nlre--nat-class-properties-safe-p
                                      (car entry) lim (1- pt))))
                           (nlre--nat-props-run-buffer entry b text (1- pt) (1- lim) nil lim)
                         (progn
                           (unless (or (eq syntax-bits 0) (eq (logand syntax-bits 16) 0))
                             (nlre--nat-syn-ensure))
                           (nlre--nat-run-buffer entry b text (1- pt) (1- lim) nil)))))
                (cond
                 ((eq r t) t)
                 ((null r)
                  (cond ((null noerror) (signal 'search-failed (list regexp)))
                        ((eq noerror t) nil)
                        (t (aset b 12 (if (= lim (1+ blen)) nil lim)) nil)))
                 (t
                  (let ((np (1+ (aref nlre--nat-caps 1))))
                    (unless inhibit-changing-match-data
                      (if (and (eq (cdr entry) 1) (<= r #x1fffffff7ffffffe))
                          (setq nlre--last-caps (+ r #x80000001))
                        (nlre--nat-publish (cdr entry) 1))
                      (setq nlre--last-buffer b))
                    (aset b 12 (if (= np (1+ blen)) nil np))
                    np))))))))))))))

(defun nlre--nat-bsearch-point (regexp bound noerror)
  "Native forward search for REGEXP holding \\= only at the match start.
Return t when declined.  The program with \\= empty runs anchored at point,
then the program with \\= failing scans on; point itself is never cached."
  (let ((b nelisp--current-buffer))
    (if (or (null b) (not (stringp regexp)) (not nlre--nat-have)
            (not (string-search "\\=" regexp))
            (not (nlre--nat-layout-ok b)) search-spaces-regexp nlre--cap-track
            (and bound (or (not (integerp bound))
                           (< bound (or (aref b 12) (1+ (aref b 13)))))))
        t
      (let* ((programs (nlre--nat-point-programs regexp (and case-fold-search t)))
             (blen (aref b 13))
             (pt (or (aref b 12) (1+ blen)))
             (narrowed (or (aref b 7) (aref b 8)))
             (base (if narrowed (or (aref b 7) 1) 1))
             (end (if narrowed (or (aref b 8) (1+ (aref b 14))) (1+ (aref b 14))))
             (lim (if bound (min bound end) end)))
        (if (or (null programs) (> pt lim)
                (and narrowed (not (nlre--nat-narrow-fold-ok b regexp))))
            t
          (let* ((ea (car programs)) (eb (cdr programs))
                 (bits-a (logand (aref (car ea) 8) 48))
                 (bits-b (logand (aref (car eb) 8) 48))
                 (pending (and (not (and (eq bits-a 0) (eq bits-b 0)))
                               syntax-propertize-function
                               (< syntax-propertize--done (point-max))
                               parse-sexp-lookup-properties
                               (not nlre--syntax-trying)))
                 (text (and (not pending)
                            (or (eq bits-a 0)
                                (nlre--nat-entry-ready ea lim (1- pt)))
                            (or (eq bits-b 0)
                                (nlre--nat-entry-ready eb lim (1- pt)))
                            (if narrowed
                                (nlre--nat-narrow-text b (- lim pt))
                              (nlre--nat-searchable-text b regexp ea))))
                 (n (- end base))
                 (start (- pt base))
                 (limit (- lim base))
                 (entry ea)
                 (result nil))
            (if (null text) (if pending 'syntax t)
              (setq result (if narrowed
                               (nlre--nat-run-region ea b text start limit n t)
                             (nlre--nat-run-buffer ea b text start limit t)))
              (when (null result)
                (setq entry eb
                      result (if narrowed
                                 (nlre--nat-run-region eb b text start limit n)
                               (nlre--nat-run-buffer eb b text start limit nil))))
              (cond
               ((eq result t) t)
               (result
                (let ((next (+ base (aref nlre--nat-caps 1))))
                  (unless inhibit-changing-match-data
                    (if (and (eq (cdr entry) 1) (< next #x40000000))
                        (setq nlre--last-caps (+ result (* base #x80000001)))
                      (nlre--nat-publish (cdr entry) base))
                    (setq nlre--last-buffer b))
                  (aset b 12 (unless (= next (1+ blen)) next))
                  next))
               ((null noerror) (signal 'search-failed (list regexp)))
               ((eq noerror t) nil)
               (t (aset b 12 (unless (= lim (1+ blen)) lim)) nil)))))))))

(defun nlre--nat-looking-at (regexp)
  "Match a single literal directly at point, otherwise try the native program."
  (if (and (stringp regexp) (= (length regexp) 1)
           (not search-spaces-regexp)
           (let ((c (aref regexp 0)))
             (or (<= ?a c ?z) (<= ?A c ?Z) (<= ?0 c ?9)))
           (or (not case-fold-search) (not (nlre--current-translate-table))))
      (let ((subject (char-after)) (literal (aref regexp 0)))
        (when (and subject
                   (if case-fold-search
                       (= (nlre--translate-char subject nil)
                          (nlre--translate-char literal nil))
                     (= subject literal)))
          (let ((start (funcall nlre--point-function)))
            (setq nlre--last-caps (vector (cons start (1+ start)))
                  nlre--last-buffer nelisp--current-buffer))
          'yes))
    (nlre--nat-looking-at-program regexp)))

(defvar nlre--nat-anchored-programs (make-hash-table :test 'equal))

(defvar nlre--nat-anchored-programs-fold (make-hash-table :test 'equal))

(defun nlre--nat-anchored-program (regexp fold)
  "Look up a program with all anchored matcher opcodes enabled."
  (if nlre--nat-cls-enable
      (nlre--nat-cache-entry
       regexp (if fold nlre--nat-anchored-programs-fold nlre--nat-anchored-programs)
       fold nil t 'any)
    (nlre--nat-program-syn regexp fold)))

(defun nlre--nat-looking-at-window (entry regexp buffer point limit fold)
  "Match a fixed-width ENTRY using just the text at POINT."
  (let ((width (nlre--nat-window-width (car entry))))
    (cond
     ((null width) t)
     ((> (+ point width) limit) nil)
     (t
      (let ((text (buffer-substring-no-properties point (+ point width))))
        (if (and fold (nlre--search-translate-table regexp text))
            t
          (let ((result (nlre--nat-run entry text 0 width t width)))
            (if (or (null result) (eq result t)) result
              (nlre--nat-publish (cdr entry) point)
              (setq nlre--last-buffer buffer)
              'yes))))))))

(defvar nlre--nat-bol-rejection nil
  "Private copy of the last anchored buffer regexp rejected by a leading BOL.")

(defun nlre--nat-looking-at-horizontal-space-eol (buffer point)
  "Match horizontal whitespace through the accessible line end at POINT."
  (let ((end point)
        (character (char-after point)))
    (while (or (eq character ?\s) (eq character ?\t))
      (setq end (1+ end) character (char-after end)))
    (when (or (null character) (eq character ?\n))
      (setq nlre--last-caps (vector (cons point end))
            nlre--last-buffer buffer)
      'yes)))

(defvar nlre--nat-narrow-lines (vector nil nil nil nil 0)
  "Vector [BUFFER TICK START END COUNT] of line matches without an edit.")

(defun nlre--nat-narrow-repeated-p (buffer base limit)
  "Count a line match in BUFFER narrowed to BASE and LIMIT.
Non-nil after 8 of them at one content tick; then mark the region as seen so
that `nlre--nat-narrow-text' copies it."
  (let ((record nlre--nat-narrow-lines)
        (tick (aref buffer 11)))
    (if (and (eq (aref record 0) buffer) (eq (aref record 1) tick)
             (eq (aref record 2) base) (eq (aref record 3) limit))
        (if (< (aref record 4) 8)
            (progn (aset record 4 (1+ (aref record 4))) nil)
          (setq nlre--nat-narrow-seen (vector buffer tick base limit)))
      (aset record 0 buffer) (aset record 1 tick)
      (aset record 2 base) (aset record 3 limit)
      (aset record 4 1)
      nil)))

(defun nlre--nat-looking-at-line (entry regexp buffer point fold)
  "Match ENTRY at POINT on just point's line of the narrowed BUFFER.
This serves a large accessible region which has no current copy, so an
edit and `looking-at' loop does not copy the whole region each time.  After
8 matches without an edit, ask for the region copy, which is memoized and
cheaper than copying a line per match.  Up to 16384 characters the copy
costs about as much as the few line matches of one edit, so it is kept.  The
program must be line-local and read no syntax.  Return `yes' or nil as a
match on the region copy would, or t when declined."
  (let ((base (or (aref buffer 7) 1))
        (limit (or (aref buffer 8) (1+ (aref buffer 14))))
        (memo nlre--nat-narrow-memo))
    (if (or (<= (- limit base) 16384)
            (not (eq (logand (aref (car entry) 8) 48) 0))
            (and memo (eq (aref memo 0) buffer) (eq (aref memo 1) (aref buffer 11))
                 (eq (aref memo 2) base) (eq (aref memo 3) limit))
            (not (nlre--nat-line-local-program-p entry regexp)))
        t
      (let* ((ceiling (min (1- limit) (+ point 4095)))
             (newline (nelisp--gb-find-char buffer ?\n (1- point) ceiling 1))
             (end (cond ((>= newline 0) (+ newline 2))
                        ((eq ceiling (1- limit)) limit))))
        ;; A longer line keeps the region copy.
        (if (or (null end) (nlre--nat-narrow-repeated-p buffer base limit)) t
          (let* ((start (max base (1- point)))
                 (view (buffer-substring-no-properties start end)))
            (if (and fold (nlre--search-translate-table regexp view)) t
              (let ((result (nlre--nat-run entry view (- point start) (- end start)
                                           t (- end start))))
                (if (or (null result) (eq result t)) result
                  (nlre--nat-publish (cdr entry) start)
                  (setq nlre--last-buffer buffer)
                  'yes)))))))))

(defun nlre--nat-looking-at-program (regexp)
  "Native `looking-at'.  Return t when declined."
  (let ((buffer nelisp--current-buffer))
    (if (or (null buffer) (not (stringp regexp))
            (not (or (eq nlre--nat-layout t) (nlre--nat-layout-ok buffer)))
            search-spaces-regexp)
        t
      (let* ((fold (and case-fold-search t))
             (entry (or (nlre--nat-anchored-program regexp fold)
                        ;; \= holds at point, where a looking-at match starts.
                        (and (string-search "\\=" regexp)
                             (nlre--nat-point-ok-p regexp)
                             (nlre--nat-point-entry regexp fold 'empty 2))))
             (program (car entry))
             ;; The word after the header: 4 * `nlre--nat-header'.
             (op (and program (aref program 148)))
             ;; The flag bits for syntax reads, tested with `eq': native
             ;; code calls out for `=' and `/='.
             (syntax-bits (and op (logand (aref program 8) 48))))
        (cond
         ((null op) t)
         ;; A leading BOL depends only on the live buffer.
         ((and (eq op 5) (not (bolp)))
          (unless (equal regexp nlre--nat-bol-rejection)
            (setq nlre--nat-bol-rejection (copy-sequence regexp)))
          nil)
         ;; Syntax is read while text is pending: propertize first.
         ((and (not (eq syntax-bits 0))
               syntax-propertize-function
               (< syntax-propertize--done (point-max))
               parse-sexp-lookup-properties
               (not nlre--syntax-trying))
          'syntax)
         (t
          (let ((narrowed (or (aref buffer 7) (aref buffer 8)))
                (point (or (aref buffer 12) (1+ (aref buffer 13))))
                (answer nil))
            ;; A leading ASCII literal can reject an ASCII character in
            ;; place when the program uses the default case translation.
            (cond
             ((and (eq op 1) (not narrowed)
                     (or (not fold)
                         (and nlre--have-function-epoch
                              (null nlre--translate-memo)
                              (eq buffer nlre--translate-memo-buffer)
                              (eq nelisp-casetab--epoch nlre--translate-memo-epoch)
                              (eq (nelisp--function-epoch) nlre--translate-memo-function-epoch)))
                     (let ((character (char-after point)))
                       (and character (< character 128)
                            (not (eq character (aref program (* 4 (1+ nlre--nat-header))))))))
              nil)
             ((and narrowed
                   (not (eq (setq answer (nlre--nat-looking-at-line
                                          entry regexp buffer point fold))
                            t)))
              answer)
             (t
              (let* ((base (or (aref buffer 7) 1))
                     (limit (or (aref buffer 8) (1+ (aref buffer 14))))
                     (text (if narrowed
                               ;; The Lisp matcher recurses once per character
                               ;; here, so a long region must stay native too.
                               (let ((slice (if (<= (- limit base) 4096)
                                                (buffer-substring-no-properties base limit)
                                              (nlre--nat-narrow-text buffer (- limit point)))))
                                 (when (and slice
                                            (or (not fold)
                                                (not (nlre--search-translate-table regexp slice))))
                                   slice))
                             (nlre--nat-searchable-text buffer regexp :probe))))
                (cond
                 ((null text)
                  (if narrowed
                      ;; Match in buffer coordinates when narrowing keeps
                      ;; the native matcher from using the full subject.
                      (if (and (equal regexp "[ \t]*$")
                               (or (not fold) (not (nlre--current-translate-table))))
                          (nlre--nat-looking-at-horizontal-space-eol buffer point)
                        t)
                    (nlre--nat-looking-at-window entry regexp buffer point limit fold)))
                 (t
                  (let ((result
                         (if (and (not (eq syntax-bits 0))
                                  (or (and narrowed
                                           (not (eq (logand syntax-bits 16) 0))
                                           (not (nlre--nat-class-properties-safe-p
                                                 program nil (1- point))))
                                      (not (nlre--nat-entry-ready entry nil (1- point)))))
                             ;; Text properties decide the syntax of this subject.
                             (cond
                              ((not narrowed)
                               (nlre--nat-props-run-buffer entry buffer text (1- point)
                                                           (1- limit) t))
                              ((and (if syntax-propertize-function
                                        (and (integerp syntax-propertize--done)
                                             (>= syntax-propertize--done limit))
                                      t)
                                    (nlre--nat-inline-properties-ready-p program))
                               (unless (eq syntax-bits 0)
                                 (nlre--nat-cls-fill))
                               (nlre--nat-run-properties
                                entry (buffer-substring base limit) (- point base)
                                (- limit base) (1+ (* 2 (- limit base)))))
                              (t t))
                           (if narrowed
                               (nlre--nat-run entry text (- point base)
                                              (- limit base) t (- limit base))
                             (nlre--nat-run-buffer entry buffer text (1- point)
                                                   (1- limit) t)))))
                    (cond ((eq result t) t)
                          ((null result) nil)
                          (t (if (and (not narrowed) (eq (cdr entry) 1)
                                      (< limit #x40000000))
                                 (setq nlre--last-caps (+ result #x80000001))
                               (nlre--nat-publish (cdr entry) base))
                             (setq nlre--last-buffer buffer)
                             'yes)))))))))))))))

;; F418: `nlre--nat-bsearch' declines class atoms, so the route below
;; handles them with the same preconditions and result protocol.

(defun nlre--nat-entry-ready (entry &optional search-end from buffer)
  "Ready the syntax maps ENTRY reads; nil when it must not run natively.
SEARCH-END is the search limit and FROM the first position the search can
read, which bound the property proof; each defaults to the buffer's edge.
BUFFER has already passed the native layout check, when supplied."
  (let ((program (car entry)))
    (if (= 0 (logand (aref program 8) 32))
        (if (= 0 (logand (aref program 8) 16)) t
          (and (or (not parse-sexp-lookup-properties)
                   (nlre--nat-class-properties-safe-p program search-end from buffer))
               (progn (nlre--nat-syn-ensure) t)))
      (nlre--nat-cls-ensure entry search-end from buffer))))

(defun nlre--nat-bsearch-cls (regexp bound noerror)
  "Native forward search from point for a class program.  Return t when declined."
  (let ((b nelisp--current-buffer))
    (if (or (null b) (not (stringp regexp))
            (not (or (eq nlre--nat-layout t) (nlre--nat-layout-ok b)))
            ;; Narrowed buffers go through `nlre--nat-bsearch-late'.
            (aref b 7) (aref b 8)
            search-spaces-regexp
            (and bound (or (not (integerp bound))
                           (< bound (or (aref b 12) (1+ (aref b 13)))))))
        t
      (let ((entry (and nlre--nat-cls-enable (> (length regexp) 0)
                        (nlre--nat-program-cls regexp (and case-fold-search t)))))
        (cond
         ((null entry) t)
         ((and (not (eq (logand (aref (car entry) 8) 48) 0))
               syntax-propertize-function
               (< syntax-propertize--done (point-max))
               parse-sexp-lookup-properties
               (not nlre--syntax-trying))
          'syntax)
         (t
          (let* ((ready (nlre--nat-entry-ready
                         entry bound (1- (or (aref b 12) (1+ (aref b 13)))) b))
                 (blen (aref b 13))
                 (pt (or (aref b 12) (1+ blen)))
                 (pmax (1+ (aref b 14)))
                 (lim (if bound (min bound pmax) pmax))
                 (text (nlre--nat-forward-text b regexp entry pt lim)))
            (if (null text) t
              (let ((r (if ready
                           (nlre--nat-run-buffer entry b text (1- pt) (1- lim) nil)
                         (nlre--nat-props-run-buffer entry b text (1- pt) (1- lim)
                                                     nil bound))))
                (cond
                 ((eq r t) t)
                 ((null r)
                  (cond ((null noerror) (signal 'search-failed (list regexp)))
                        ((eq noerror t) nil)
                        (t (aset b 12 (if (= lim (1+ blen)) nil lim)) nil)))
                 (t
                  (let ((np (1+ (aref nlre--nat-caps 1))))
                    (unless inhibit-changing-match-data
                      (if (and (eq (cdr entry) 1) (<= r #x1fffffff7ffffffe))
                          (setq nlre--last-caps (+ r #x80000001))
                        (nlre--nat-publish (cdr entry) 1))
                      (setq nlre--last-buffer b))
                    (aset b 12 (if (= np (1+ blen)) nil np))
                    np))))))))))))

;; The searches above decline a narrowed buffer, so an ordinary search pays
;; nothing for the routes below.

(defun nlre--nat-bsearch-narrowed (regexp bound noerror literal)
  "Native forward search in a narrowed buffer.  Return t when declined.
LITERAL means that REGEXP is plain text."
  (let ((b nelisp--current-buffer))
    (if (or (null b) (not (stringp regexp)) (= (length regexp) 0)
            (not (nlre--nat-layout-ok b)) search-spaces-regexp
            (not (or (aref b 7) (aref b 8)))
            (and bound (or (not (integerp bound))
                           (< bound (or (aref b 12) (1+ (aref b 13)))))))
        t
      (let* ((fold (and case-fold-search t))
             (entry (cond
                     (literal (nlre--nat-program regexp fold t))
                     ;; The category scan is not region aware.
                     ((and (= (length regexp) 4) (eq (aref regexp 0) ?\\)
                           (memq (aref regexp 1) '(?c ?C)) (eq (aref regexp 3) ?+))
                      nil)
                     (t (nlre--nat-program-syn regexp fold))))
             (r (if entry (nlre--nat-bsearch-narrow entry b regexp bound noerror) t)))
        (if (or literal (not (eq r t)) (not nlre--nat-cls-enable)) r
          (let ((class-entry (nlre--nat-program-cls regexp fold)))
            (if class-entry
                (nlre--nat-bsearch-narrow class-entry b regexp bound noerror)
              t)))))))

(defun nlre--nat-bsearch-late (regexp bound noerror)
  "Try the routes for a narrowed buffer and for \\=; t when both decline."
  (let ((r (nlre--nat-bsearch-narrowed regexp bound noerror nil)))
    (if (eq r t) (nlre--nat-bsearch-point regexp bound noerror) r)))

(defun nlre--nat-bsearch-back (regexp limit noerror count)
  "Native backward search from point down to LIMIT, COUNT repetitions.
Like GNU's `re_search_2' with a negative range, the matcher visits starts in
descending order and a match may not end past the original point.  LIMIT
is an integer already clamped to the buffer.  Return t when declined."
  (let ((b nelisp--current-buffer))
    (if (or (null b) (not (stringp regexp)) (not (integerp limit))
            (not (nlre--nat-layout-ok b))
            search-spaces-regexp)
        t
      (let* ((fold (and case-fold-search t))
             (entry (and (> (length regexp) 0)
                         (or (nlre--nat-program-syn regexp fold)
                             (and nlre--nat-cls-enable
                                  (nlre--nat-program-cls regexp fold))))))
        (when (and entry
                   (not (eq (logand (aref (car entry) 8) 48) 0))
                   syntax-propertize-function
                   (< syntax-propertize--done (point-max))
                   parse-sexp-lookup-properties)
          (nlre--syntax-step-backward regexp))
        (cond
         ((null entry) t)
         ((or (aref b 7) (aref b 8))
          (nlre--nat-bsearch-back-narrow entry b regexp limit noerror count))
         (t
          (let* ((ready (nlre--nat-entry-ready entry nil (1- limit)))
                 (blen (aref b 13))
                 (pt (or (aref b 12) (1+ blen)))
                 (text (and (>= pt limit) (nlre--nat-searchable-text b regexp entry))))
            (if (null text) t
              (let* ((cursor (1- pt))
                     (lower (- limit))
                     (remaining count)
                     (r (if ready
                            (nlre--nat-run-buffer entry b text cursor lower nil)
                          (nlre--nat-props-run-buffer entry b text cursor lower nil))))
                (while (and r (not (eq r t)))
                  (setq cursor (aref nlre--nat-caps 0)
                        remaining (1- remaining)
                        r (and (> remaining 0)
                               (if ready
                                   (nlre--nat-run-buffer entry b text cursor lower nil)
                                 (nlre--nat-props-run-buffer entry b text cursor lower nil)))))
                (if (eq r t) t
                  ;; A miss leaves the previous successful repetition's
                  ;; native captures intact. Publish those even on failure.
                  (when (< remaining count)
                    (nlre--nat-publish (cdr entry) 1)
                    (setq nlre--last-buffer b))
                  (cond
                   ((= remaining 0)
                    (let ((np (1+ cursor)))
                      (aset b 12 (if (= np (1+ blen)) nil np))
                      np))
                   ((null noerror) (signal 'search-failed (list regexp)))
                   ((eq noerror t) nil)
                   (t (aset b 12 (if (= limit (1+ blen)) nil limit)) nil))))))))))))

(defvar nlre--nat-layout 'unknown
  "t when `nelisp-buffer' slots are laid out as `nlre--nat-bsearch' expects.")

(defun nlre--nat-layout-ok (b)
  (when (eq nlre--nat-layout 'unknown)
    (setq nlre--nat-layout
          (and nlre--nat-have (recordp b) (fboundp 'nelisp-buffer-pend)
               (= (length b) 21)
               (eq (aref b 7) (nelisp-buffer-narrow-start b))
               (eq (aref b 8) (nelisp-buffer-narrow-end b))
               (= (aref b 11) (nelisp-buffer-tick b))
               (eq (aref b 12) (nelisp-buffer-pend b))
               (= (aref b 13) (nelisp-buffer-blen b))
               (= (aref b 14) (nelisp-buffer-len b))
               (eq (aref b 15) (nelisp-buffer-tcache b)))))
  nlre--nat-layout)

;; ---- public entry ----

(defvar nlre--last-caps nil
  "Capture vector, or packed whole-match positions of a native match.")

(defvar nlre--last-buffer nil
  "Buffer owning `nlre--last-caps', or nil when positions are string offsets.")

;; Reuse one capture vector per scan and reject impossible leading characters
;; before entering the backtracker (Doc 201 §5.4).

(defun nlre--leading-lit-char (nodes)
  "Return the one character every match of NODES must start with, or nil."
  (and (consp nodes)
       (let ((nd (car nodes)))
         (and (consp nd) (eq (car nd) :lit) (nth 1 nd)))))

(defun nlre--leading-literal-text (nodes)
  "Return NODES' required literal prefix, ignoring initial assertions.
Assertions consume no characters. The candidate matcher still checks them
against the original subject, including live syntax properties."
  (let ((rest nodes) (out "") (count 0))
    (while (memq (caar rest) '(:bos :bol :wordedge :symedge))
      (setq rest (cdr rest)))
    (while (and rest (consp (car rest)) (eq (car (car rest)) :lit))
      (setq out (concat out (char-to-string (nth 1 (car rest))))
            count (1+ count)
            rest (cdr rest)))
    (and (> count 0) out)))

;; PERF (Doc 205 split-string follow-up, 2026-09-28): `nlre--leading-lit-char'
;; only ever fires for a bare `:lit', so a pattern like "[ \t\n]+" -- a
;; `:plus' of a `:set', with no single leading literal -- got no filter at
;; all: every rejected position paid a full `nlre--match-list' `:plus'
;; rewrite-and-recurse.  `:plus'/`:lazyplus' require >=1 repetition, so the
;; wrapped atom must hold at the candidate start exactly like a bare `:lit'
;; does; `:star'/`:opt'/lazy variants are excluded below because they allow
;; zero repetitions, so a match can start there even when the atom itself
;; does not.  The tags matched here are the same fixed-width, capture-free
;; ones `nlre--single-atom-node' already trusts for its own fast plan.

(defun nlre--leading-required-atom (nodes)
  "Return the leading fixed-width atom NODES's first match must satisfy at
its start position, or nil.  This is either a bare `:lit'/`:any'/`:set'/
`:word'/`:space'/`:syntax' node, or one wrapped in a `:plus'/`:lazyplus'."
  (and (consp nodes)
       (let ((nd (car nodes)))
         (and (consp nd)
              (cond
               ((memq (car nd) '(:lit :any :set :word :space :syntax)) nd)
               ((memq (car nd) '(:plus :lazyplus))
                (let ((inner (nth 1 nd)))
                  (and (consp inner)
                       (memq (car inner) '(:lit :any :set :word :space :syntax))
                       inner)))
               (t nil))))))

(defun nlre--caps-clear (v)
  "Set every slot of vector V to nil.
`fillarray' is not available on the standalone reader prelude."
  (let ((k (length v)))
    (while (> k 0)
      (setq k (1- k))
      (aset v k nil))))

(defun nlre-string-match (regexp string &optional start max-end public)
  "`string-match' through the native matcher, else the Lisp one below."
  (let ((r (if nlre--nat-have (nlre--nat-sm regexp string start max-end nil (and case-fold-search t) public) t)))
    (if (eq r t) (nlre-string-match-lisp regexp string start max-end) r)))

(defun nlre--starter-source (node fold)
  "Return a conservative candidate regexp for NODE, or nil.
Line assertions are retained per alternative.  Other assertions remain the
responsibility of the matcher, which sees the unchanged subject and bounds.
Only ASCII consuming starts are summarized; live case tables are excluded
by the caller, and the two non-ASCII ASCII-fold equivalents are explicit."
  (let ((tag (car node)))
    (cond
     ((eq tag :group) (nlre--starter-source (nth 2 node) fold))
     ((eq tag :seq)
      (let ((nodes (nth 1 node)))
        (if (memq (caar nodes) '(:bol :bos)) "^"
          (and nodes (nlre--starter-source (car nodes) fold)))))
     ((eq tag :alt)
      (let ((branches (nth 1 node)) (source "") (ok t))
        (while (and branches ok)
          (let ((part (nlre--starter-source (list :seq (car branches)) fold)))
            (if part
                (setq source (concat source (if (equal source "") "" "\\|") part))
              (setq ok nil)))
          (setq branches (cdr branches)))
        (and ok (not (equal source "")) source)))
     (t
      (let ((map (make-vector 128 0)) (c 0) chars)
        (when (and (nlre--first-map-fill node map fold t)
                   (= 0 (aref map ?\])) (= 0 (aref map ?-))
                   (= 0 (aref map ?^)))
          (while (< c 128)
            (when (= 1 (aref map c)) (push c chars))
            (setq c (1+ c)))
          (and chars
               (concat "[" (apply #'string (nreverse chars)) "]"
                       (if (and fold (= 1 (aref map ?k))) "\\|K" "")
                       (if (and fold (= 1 (aref map ?s))) "\\|ſ" "")))))))))

(defun nlre--starter-program (compiled fold)
  "Return a native scan program for proven starter characters of COMPILED."
  (when (and nlre--nat-have (> (length compiled) 9))
    (let ((entry (aref compiled 9)))
      (unless entry
        (let ((map (make-vector 128 0)))
          (when (and (nlre--first-map-fill (aref compiled 0) map fold t)
                     ;; These characters need special placement in a bracket.
                     (= 0 (aref map ?\])) (= 0 (aref map ?-))
                     (= 0 (aref map ?^)))
            (let ((byte 0) (chars nil))
              (while (< byte 128)
                (when (= (aref map byte) 1) (push byte chars))
                (setq byte (1+ byte)))
              (when chars
                ;; Under the built-in fold, only Kelvin sign and long s
                ;; have ASCII lowercase counterparts. Scan them literally.
                (let* ((pattern (concat "[" (apply #'string (nreverse chars)) "]"
                                        (if (and fold (= 1 (aref map ?k))) "\\|K" "")
                                        (if (and fold (= 1 (aref map ?s))) "\\|ſ" "")))
                       (program (let ((case-fold-search nil)
                                      (search-spaces-regexp nil))
                                  (nlre--nat-compile pattern nil))))
                  (when program (setq entry (cons program 1)))))))
        ;; The flat first map cannot represent nullable/unknown starts.
        ;; Preserve line anchors separately in each branch instead: an
        ;; anchored branch needs only line-start candidates, regardless of
        ;; its consuming prefix. Unsupported unanchored branches decline.
        (unless entry
          (let* ((nlre--caps nlre--caps)
                 (source (nlre--starter-source (aref compiled 0) fold)))
            (when source
              (let* ((case-fold-search nil) (search-spaces-regexp nil)
                     (program (nlre--nat-compile source nil)))
                (when program (setq entry (cons program 1)))))))
        (aset compiled 9 (or entry 'none))))
      (if (eq entry 'none) nil entry))))

(defun nlre--string-match-lisp-1 (regexp string &optional start max-end)
  "Pure-elisp `string-match'; return match start index, or nil.
START is the first candidate start.  If MAX-END is non-nil, require the
match to end at or before that index while preserving anchors against all
of STRING.  Sets `nlre--match-data' as usual."
  (setq nlre--string-match-calls (1+ nlre--string-match-calls))
  (when (and nlre--string-match-counter-file
             (= (mod nlre--string-match-calls nlre--string-match-counter-interval) 0)
             (fboundp 'nl-write-file))
    (nl-write-file nlre--string-match-counter-file
                   (format "%d" nlre--string-match-calls)))
  ;; GNU sets up the search's syntax table per search; a reset is enough
  ;; here, and unlike a dynamic binding it costs nothing on the plain path.
  (setq nlre--syntax-table nil)
  (let* ((nlre--fold case-fold-search)
         (nlre--translate-table
          (and case-fold-search (nlre--search-translate-table regexp string)))
         (compiled (nlre--compiled-pattern regexp))
         (nlre--compiled-class-table (aref compiled 10))
         (nlre--compiled-category-table (aref compiled 11))
         (n (length string))
         (i (or start 0))
         (quick (and (null nlre--translate-table)
                     (> (length compiled) 7) (aref compiled 7))))
    (if (and quick
             (if (eq (aref quick 0) :missing)
                 ;; A required character lies inside any match, so none can
                 ;; start at or after I unless it occurs at or after I.
                 ;; Searching from I (not 0) keeps the cost proportional to
                 ;; the distance scanned, as GNU's search from START is.
                 (not (string-search (aref quick 1) string i))
               (and (<= (aref quick 2) n)
                    (string-search (aref quick 1) string (aref quick 2)))))
        nil
      (let* ((nlre--pattern-multibyte (aref compiled 5))
             (limit (if max-end (max 0 (min n max-end)) n))
             (nlre--match-end-limit limit)
             (ng (aref compiled 1))
             (plan (let ((p (aref compiled 2)))
                     ;; A mutable canonical table can distinguish a character
                     ;; set's retained raw ranges from a folded literal variant.
                     (if (and nlre--fold nlre--translate-table p
                              (memq (aref p 0) '(:suffix :greedy-suffix))
                              (aref p 10)) nil p)))
             ;; Finite plans with the common two full captures construct the
             ;; three spans directly, avoiding a generic capture traversal.
             (simple-caps (and (not nlre--boundary-properties)
                               (null max-end) plan (eq (aref plan 0) :greedy-suffix)
                               (aref plan 11)))
             (caps (unless simple-caps (make-vector ng nil)))
             (hit nil))
	(setq nlre--caps caps)
	(cond
	 ;; Test the O(1) kind predicate before reading character 0: on a
	 ;; multibyte string the read moves the string's single char/byte
	 ;; cursor to the start, so the next access near START had to walk the
	 ;; whole prefix again on every call.
	 ((and nlre--fold (> n 0) (not nlre--inhibit-search-fastmap)
               (not (multibyte-string-p string)) (>= (aref string 0) 128)
               (nlre--anchored-search-reject-p (aref compiled 0) (aref string 0)))
	  nil)
	 ;; A literal and a set run only need LIMIT (N without MAX-END): their
	 ;; matches cannot see past what they consume, so a buffer search that
	 ;; passes MAX-END uses them too.
	 ((and plan (eq (aref plan 0) :literal))
	  (setq nlre--fast-plan-hits (1+ nlre--fast-plan-hits)
		hit (nlre--literal-plan-match plan string i limit))
	  (if (and hit (<= (+ hit (length (aref plan 1))) limit))
              (aset caps 0 (cons hit (+ hit (length (aref plan 1)))))
            (setq hit nil)))
	 ((and (not nlre--boundary-properties) (null max-end) plan (eq (aref plan 0) :suffix))
	  (setq nlre--fast-plan-hits (1+ nlre--fast-plan-hits))
	  (let ((result (nlre--suffix-plan-match plan string i n)))
            (when result
              (setq hit (car result))
              (nlre--plan-set-caps caps (cdr result) hit n))))
	 ((and (not nlre--boundary-properties) (null max-end) plan (eq (aref plan 0) :greedy-suffix))
	  (setq nlre--fast-plan-hits (1+ nlre--fast-plan-hits))
	  (let ((result (nlre--greedy-suffix-plan-match plan string i n)))
            (when result
              (let ((suffix-start (car result)))
		(setq hit 0)
		(if simple-caps
                    (setq caps (vector (cons 0 n) (cons 0 suffix-start)
                                       (cons suffix-start n)))
		  (nlre--plan-set-caps caps (cdr result) suffix-start n)
		  (aset caps 0 (cons 0 n))
		  (aset caps (aref plan 4) (cons 0 suffix-start)))))))
	 ((and (not nlre--boundary-properties) plan (eq (aref plan 0) :setrun)
               (null nlre--translate-table))
	  (let ((r (nlre--setrun-match plan string i limit)))
            (when r
              (setq hit (car r))
              (aset caps 0 r))))
	 ((and (not nlre--boundary-properties) (null max-end) plan (eq (aref plan 0) :atom))
	  (setq nlre--fast-plan-hits (1+ nlre--fast-plan-hits)
		hit (nlre--atom-plan-match plan string i n))
	  (when hit (aset caps 0 (cons hit (1+ hit)))))
	 ((and (not nlre--boundary-properties) (null max-end) plan (eq (aref plan 0) :syntax-run)
               nlre--have-char-syntax)
	  (setq nlre--fast-plan-hits (1+ nlre--fast-plan-hits)
		hit (nlre--syntax-run-plan-match plan string i n caps)))
	 (t
	  (let* ((top (nlre--seq-nodes (aref compiled 0)))
                 ;; Only a byte8 candidate needs GNU's category first-map
                 ;; classifier. ASCII positions are admitted in match-candidate.
                 (no-byte-category (multibyte-string-p string))
                 (pre (or (and (null nlre--translate-table)
                               (> (length compiled) 6) (aref compiled 6))
                          (and (> (length compiled) 3) (aref compiled 3))))
		 (prefix (and (> (length compiled) 4) (aref compiled 4)))
		 (lead (and (not prefix) (nlre--leading-lit-char top)))
		 (req-atom (and (not prefix) (not lead)
				(nlre--leading-required-atom top))))
            ;; Literal prefilters do not depend on syntax properties. The
            ;; required syntax atom below reads the live property at each pos.
            (when (or prefix lead req-atom)
              (setq nlre--leading-filter-calls (1+ nlre--leading-filter-calls)))
            (cond
             ((and pre (nlre--prefilter-reject-p pre string i n)) nil)
             ;; Anchored by \` (also inside leading groups): only position 0.
             ((and pre (car pre))
              (when (> ng 1) (nlre--caps-clear caps))
              (let ((e (nlre--match-list top string 0 n)))
		(when e
		  (aset caps 0 (cons 0 e))
		  (setq hit 0))))
             (prefix
              (let ((m (length (aref prefix 1))))
		(while (and (not hit) (<= (+ i m) limit))
		  (let ((candidate (nlre--literal-plan-match prefix string i limit)))
                    (if (or (null candidate) (> (+ candidate m) limit))
			(setq i (1+ limit))
                      (setq i candidate)
                      (when (> ng 1) (nlre--caps-clear caps))
                      (let ((e (nlre--match-candidate top string i n no-byte-category)))
			(if e
                            (progn (aset caps 0 (cons i e)) (setq hit i))
			  (setq i (1+ i)))))))))
             (lead
              (while (and (not hit) (< i limit))
		(if (not (nlre--literal-char-equal-p
			  lead nlre--pattern-multibyte
			  (aref string i) (multibyte-string-p string)))
                    (setq i (1+ i))
		  (when (> ng 1) (nlre--caps-clear caps))
		  (let ((e (nlre--match-candidate top string i n no-byte-category)))
                    (if e
			(progn (aset caps 0 (cons i e)) (setq hit i))
                      (setq i (1+ i)))))))
             (req-atom
              ;; Same cheap-reject idea as the `:lit' branch above, generalized
              ;; to any single-char atom (see `nlre--leading-required-atom').
              ;; Inlined rather than calling `nlre--match-atom1' -- that call
              ;; would repeat the bounds check this loop's own `(< i limit)'
              ;; already guarantees, and this loop runs once per rejected
              ;; character, so each avoided function call matters.
              (let ((tag (car req-atom)))
		(while (and (not hit) (< i limit))
		  (let ((c (aref string i)))
                    (if (not (cond
                              ((eq tag :lit)
                               (nlre--literal-char-equal-p
				(nth 1 req-atom) nlre--pattern-multibyte
				c (multibyte-string-p string)))
                              ((eq tag :any) (not (eq (nlre--fold-char c) ?\n)))
                              ((eq tag :set) (nlre--set-node-match
                                              req-atom c (not (multibyte-string-p string))))
                              ((eq tag :word)
                               (let ((w (if nlre--boundary-properties
                                            (nlre--syntax-at-p ?w string i c)
                                          (nlre--word-p c))))
                                 (if (nth 1 req-atom) (not w) w)))
                              ((eq tag :space)
                               (let ((w (nlre--space-p c))) (if (nth 1 req-atom) (not w) w)))
                              ((eq tag :syntax)
                               (let ((m (if nlre--boundary-properties
                                            (nlre--syntax-at-p (nth 1 req-atom) string i c)
                                          (nlre--syntax-p (nth 1 req-atom) c))))
				 (if (nth 2 req-atom) (not m) m)))
                              (t nil)))
			(setq i (1+ i))
                      (when (> ng 1) (nlre--caps-clear caps))
                      (let ((e (nlre--match-candidate top string i n no-byte-category)))
			(if e
                            (progn (aset caps 0 (cons i e)) (setq hit i))
			  (setq i (1+ i)))))))))
             ;; A pattern that starts with \` can only match at index 0, and one
             ;; that starts with ^ only at index 0 or right after a newline.
             ;; Without these two arms every rejected position paid a full
             ;; `nlre--match-list' attempt, so a failing "^ZZZ" scan cost the
             ;; same per character as a real match attempt.
             ((eq (car-safe (car top)) :bos)
              (when (= i 0)
		(when (> ng 1) (nlre--caps-clear caps))
		(let ((e (nlre--match-list top string 0 n)))
		  (when e
                    (aset caps 0 (cons 0 e))
                    (setq hit 0)))))
             ((eq (car-safe (car top)) :bol)
              (while (and (not hit) (<= i limit))
		(if (or (= i 0) (eq (aref string (1- i)) ?\n))
                    (progn
                      (when (> ng 1) (nlre--caps-clear caps))
                      (let ((e (nlre--match-candidate top string i n no-byte-category)))
			(if e
                            (progn (aset caps 0 (cons i e)) (setq hit i))
			  (setq i (1+ i)))))
		  ;; Jump to the position after the next newline (or past LIMIT).
		  (let ((nl (nlre--literal-search "\n" string i)))
                    (setq i (if nl (1+ nl) (1+ limit)))))))
             (t
              (let* ((fmap (and (not nlre--boundary-properties) (null nlre--translate-table)
				(> (length compiled) 8) (aref compiled 8)))
                     (scanner (and (not nlre--boundary-properties) (null nlre--translate-table) (multibyte-string-p string)
				   (nlre--starter-program compiled nlre--fold))))
		(while (and (not hit) (<= i limit))
		  (when scanner
                    (let ((result (nlre--nat-run scanner string i limit nil n)))
                      (cond ((null result) (setq i (1+ limit)))
                            ((eq result t) (setq scanner nil))
                            (t (setq i (aref nlre--nat-caps 0))))))
		  (when (<= i limit)
                    (if (and (not scanner) fmap (< i n)
                             (let ((fc (aref string i)))
                               (and (< fc 128) (eq (aref fmap fc) 0))))
			(setq i (1+ i))
                      (when (> ng 1) (nlre--caps-clear caps))
                      (let ((e (nlre--match-candidate top string i n no-byte-category)))
			(if e
                            (progn (aset caps 0 (cons i e)) (setq hit i))
			  (setq i (1+ i)))))))))))))
	(when hit
	  (setq nlre--last-caps caps)
	  hit)))))

(defun nlre-string-match-lisp (regexp string &optional start max-end)
  "`string-match' for what the plain native route declined: class programs

(when `nlre--nat-cls-enable'), else the Lisp matcher."
  (let ((r (if (and nlre--nat-cls-enable nlre--nat-have
                      (not (nlre--category-regexp-p regexp)))
               (nlre--nat-sm-cls regexp string start max-end)
             t)))
    (if (eq r t)
        (if (and (not nlre--boundary-properties) (nlre--boundary-properties-p string)
           (nlre--syntax-properties-needed-p regexp))
            (let ((nlre--boundary-properties t) (nlre--string-boundary-context t))
              (nlre--string-match-lisp-1 regexp string start max-end))
          (nlre--string-match-lisp-1 regexp string start max-end))
      r)))

(defun nlre--caps-vector (caps)
  "Return the capture vector as pairs of positions."
  (cond
   ((fixnump caps) (vector (cons (ash caps -31) (logand caps #x7fffffff))))
   ((and (vectorp caps) (> (length caps) 0) (fixnump (aref caps 0)))
    (let* ((n (length caps)) (result (make-vector n nil)) (i 0))
      (while (< i n)
        (let ((span (aref caps i)))
          (when span (aset result i (cons (ash span -31) (logand span #x7fffffff)))))
        (setq i (1+ i)))
      result))
   (t caps)))

(defun nlre-match-beginning (n)
  (unless (fixnump n)
    (signal 'wrong-type-argument (list 'fixnump n)))
  (when (< n 0) (signal 'args-out-of-range (list n 0)))
  (if (fixnump nlre--last-caps)
      (and (= n 0) (ash nlre--last-caps -31))
    (and nlre--last-caps (< n (length nlre--last-caps))
         (let ((c (aref nlre--last-caps n)))
           (if (fixnump c) (ash c -31) (car c))))))

(defun nlre-match-end (n)
  (unless (fixnump n)
    (signal 'wrong-type-argument (list 'fixnump n)))
  (when (< n 0) (signal 'args-out-of-range (list n 0)))
  (if (fixnump nlre--last-caps)
      (and (= n 0) (logand nlre--last-caps #x7fffffff))
    (and nlre--last-caps (< n (length nlre--last-caps))
         (let ((c (aref nlre--last-caps n)))
           (if (fixnump c) (logand c #x7fffffff) (cdr c))))))

(defun nlre--reuse-list (reuse data)
  (if (not (consp reuse)) data
    (let ((cell reuse) previous)
      (while (consp cell)
        (setcar cell (car data))
        (setq previous cell cell (cdr cell) data (cdr data)))
      (when data (setcdr previous data))
      reuse)))

(defun nlre-match-data (&optional integers reuse reseat)
  "Return flattened match data for the last NeLisp regexp match."
  (if (and (fixnump nlre--last-caps) (null nlre--last-buffer) (null reuse))
      (list (ash nlre--last-caps -31) (logand nlre--last-caps #x7fffffff))
    (let* ((caps (nlre--caps-vector nlre--last-caps))
           (n (and caps (length caps))))
      ;; An all-unmatched capture vector has no effective registers.
      (while (and n (> n 0) (null (aref caps (1- n))))
        (setq n (1- n)))
      (cond
        ((and (= (or n 0) 0) (or caps nlre--last-buffer))
         (if (consp reuse)
             (let ((cell reuse) (first t))
               (while (consp cell)
                 (let ((old (car cell)))
                   (when (and reseat (markerp old))
                     (set-marker old nil))
                   (setcar cell (and first integers nlre--last-buffer)))
                 (setq first nil
                       cell (cdr cell)))
               reuse)
           (and integers nlre--last-buffer (list nlre--last-buffer))))
        ((and caps (> n 0))
         ;; GNU RESEAT: the markers already in REUSE are detached, so they leave
         ;; the buffer's marker chain at once instead of at the next collection.
         (when (and reseat (consp reuse))
           (let ((cell reuse))
             (while (consp cell)
               (when (markerp (car cell)) (set-marker (car cell) nil))
               (setq cell (cdr cell)))))
         (let ((out nil))
           (if (or integers (null nlre--last-buffer))
               (progn
                 (when nlre--last-buffer (setq out (list nlre--last-buffer)))
                 ;; Build the final spine directly, including any unmatched
                 ;; groups before the last participating group.
                 (while (> n 0)
                   (setq n (1- n))
                   (let ((span (aref caps n)))
                     (setq out (cons (car span) (cons (cdr span) out))))))
             (let ((i 0))
               (while (< i n)
                 (let ((span (aref caps i)))
                   ;; Keep the harvested IR independent of the bootstrap and
                   ;; package versions of `dolist', whose expansions differ.
                   (let ((positions (if span (list (car span) (cdr span)) '(nil nil))))
                     (while positions
                       (let ((pos (car positions)))
                         (setq out (cons (and pos (set-marker (make-marker) pos nlre--last-buffer))
                                         out)))
                       (setq positions (cdr positions)))))
                 (setq i (1+ i))))
             (setq out (nreverse out)))
           (nlre--reuse-list reuse out)))
        (t nil)))))

(defun nlre--caps-offset (offset)
  (setq nlre--last-caps (nlre--caps-vector nlre--last-caps))
  (let ((i 0) (n (length nlre--last-caps)))
    (while (< i n)
      (let ((span (aref nlre--last-caps i)))
        (when span
          (aset nlre--last-caps i
                (cons (+ offset (car span)) (+ offset (cdr span))))))
      (setq i (1+ i)))))

;; PERF (search-forward quadratic-cost fix, 2026-09-28): each of the three
;; functions below used to hand `nlre-string-match' a freshly built
;; `(buffer-substring base LIMIT)' -- a copy of everything from point out
;; to BOUND/`point-max', even when the match (or non-match) lay a handful
;; of characters away.  On a buffer with no BOUND that copy was the whole
;; remaining buffer, EVERY call, so a loop like `(while (search-forward
;; "\n" nil t) ...)' paid O(buffer size) per match instead of O(distance
;; to the next match): measured 36.7s for an 80KB buffer vs. 0.11s for a
;; 2KB buffer of the same shape (should be ~linear, i.e. ~40x, not ~334x).
;; `nlre-string-match' already takes START/MAX-END to scan a window of an
;; existing string without copying it, so the fix is to hand it `(buffer-
;; string)' (itself memoized per buffer against a content tick -- see
;; `nelisp-buffer-string' in src/nelisp-buffer.el / this file's own
;; scripts/ stdlib prelude mirror) instead of a fresh substring,
;; with START/MAX-END doing the windowing that used to require a copy.
;; `nlre--caps-offset' then wants 1 (0-based full-string index -> 1-based
;; buffer position), not BASE, since index 0 of the whole-buffer string is
;; always buffer position 1, regardless of where the scan started.
;;
;; `nelisp-buffer-string' always returns BUF's UNRESTRICTED text, so a
;; narrowed buffer takes the pre-fix path (`buffer-substring' over
;; exactly [BASE, LIMIT)): narrowing is not exercised by this fix's own
;; timing case and is left at its original, correctness-preserving
;; cost.  `nlre--buffer-narrowed-p' below decides which path applies,
;; using only already-public names so this file does not need to know
;; about `nelisp-buffer''s narrow-start/narrow-end slots directly.
;;
;; One side effect, verified against Emacs 31.1 rather than assumed: the
;; pre-fix substring truncated to BOUND also truncated what `$'/`\'' saw
;; as "the end of the string", so `(re-search-forward "hello$" 6 t)' on
;; buffer text "helloworld" incorrectly matched at BOUND=6 (there is no
;; newline or buffer end there).  Real Emacs's anchors ignore BOUND (they
;; only care about a real newline or true `point-max'), and passing the
;; untruncated whole-buffer string now agrees with that -- a correctness
;; improvement of the same fix, not a separate change.
;; GNU compiles these buffer primitives to opcodes the standalone VM does not
;; admit, which demoted every function using them to the interpreter (about
;; 14 us per call).  Calling them through variables keeps the callers byte-code.

(defvar nlre--point-function #'point)

(defvar nlre--point-min-function #'point-min)

(defvar nlre--point-max-function #'point-max)

(defvar nlre--goto-char-function #'goto-char)

(defvar nlre--buffer-size-function #'buffer-size)

(defvar nlre--buffer-substring-function #'buffer-substring)

(defun nlre--buffer-narrowed-p ()
  "Non-nil if the current buffer's accessible range is not the whole
buffer."
  (or (/= (funcall nlre--point-min-function) 1) (/= (funcall nlre--point-max-function) (1+ (buffer-size)))))

;; `looking-at' needs a match starting exactly at point, so it tries that one
;; position (GNU's looking_at_1 calls re_match_2 once) instead of scanning
;; forward and discarding any later match.

(defun nlre--match-at (regexp string pos max-end)
  "Return the capture vector of REGEXP matching STRING exactly at POS, or nil.
MAX-END bounds match consumption; anchors still see all of STRING."
  (if (and (not nlre--boundary-properties) (nlre--boundary-properties-p string)
           (nlre--syntax-properties-needed-p regexp))
      (let ((nlre--boundary-properties t) (nlre--string-boundary-context t))
        (nlre--match-at regexp string pos max-end))
    (progn
      (setq nlre--syntax-table nil)
      (let* ((nlre--fold case-fold-search)
             (nlre--translate-table
              (and case-fold-search (nlre--search-translate-table regexp string)))
             (compiled (nlre--compiled-pattern regexp))
             (nlre--compiled-class-table (aref compiled 10))
             (nlre--pattern-multibyte (aref compiled 5))
             (n (length string))
             (limit (max 0 (min n max-end)))
             (nlre--match-end-limit limit)
             (caps (make-vector (aref compiled 1) nil))
             (nlre--caps caps)
             (plan (aref compiled 2))
             (end (if (and (not nlre--boundary-properties) plan (eq (aref plan 0) :setrun)
			   (null nlre--translate-table))
                      (nlre--setrun-at plan string pos limit)
                    (nlre--match-candidate (nlre--seq-nodes (aref compiled 0))
					   string pos n))))
	(when end
	  (aset caps 0 (cons pos end))
	  caps)))))

(defvar nlre--window-first 256
  "Characters of buffer text a windowed search first copies past its start.")

(defvar nlre--window-growth 8
  "Factor by which a windowed search widens its window after a miss.")

(defvar nlre--rx-cache nil)

(defvar nlre--rx-cache-entry nil)

(defvar nlre--rx-cache-budget 0)

(declare-function nlre--rx-to-string-original "ext:rx" (form &optional no-group))

;; The vendor library declares these special variables when it loads. Read
;; their symbol values so declarations here cannot extend the lexical
;; environment of providers concatenated after this file in the prelude.

(defun nlre--rx-cache-key-form (form)
  "Copy a small, self-contained rx FORM, or throw on a dynamic construct."
  (when (< (setq nlre--rx-cache-budget (1- nlre--rx-cache-budget)) 0)
    (throw 'nlre--rx-uncacheable nil))
  (cond
   ((consp form)
    (let ((operator (car form)) (args (cdr form)) copied)
      (unless (and (memq operator (symbol-value 'rx--builtin-forms))
                   (not (memq operator '(eval regexp regex))))
        (throw 'nlre--rx-uncacheable nil))
      (while (consp args)
        (push (nlre--rx-cache-key-form (pop args)) copied))
      (when args (throw 'nlre--rx-uncacheable nil))
      (cons operator (nreverse copied))))
   ((stringp form)
    (unless (and (<= (string-bytes form) 256)
                 (not (text-properties-at 0 form))
                 (not (next-property-change 0 form)))
      (throw 'nlre--rx-uncacheable nil))
    (copy-sequence form))
   ((or (integerp form)
        ;; The obsolete atom ANY can emit a warning when compiling.
        (and (memq form (symbol-value 'rx--builtin-symbols)) (not (eq form 'any))))
    form)
   (t (throw 'nlre--rx-uncacheable nil))))

(defun nlre--rx-cache-same-kind-p (form key)
  "Check the string attributes that the equal hash of FORM and KEY ignores."
  (cond ((consp key)
         (and (nlre--rx-cache-same-kind-p (car form) (car key))
              (nlre--rx-cache-same-kind-p (cdr form) (cdr key))))
        ((stringp key)
         (and (eq (multibyte-string-p form) (multibyte-string-p key))
              (not (text-properties-at 0 form))
              (not (next-property-change 0 form))))
        (t t)))

(defun nlre--rx-to-string-cached (form &optional no-group)
  "Reuse translations of composite built-in rx FORM, with grouping as requested."
  ;; Translating a single operand is cheaper than validating a memo hit.
  (if (or (not (consp (cdr-safe (cdr-safe form))))
          (symbol-value 'rx-constituents) (symbol-value 'rx--local-definitions)
          (not (symbol-value 'rx--greedy)) (symbol-value 'rx--delayed-evaluation))
      (nlre--rx-to-string-original form no-group)
    (let* ((bare (and no-group t))
           (key (cons form bare))
           (entry (gethash key nlre--rx-cache)))
      (if (and entry (nlre--rx-cache-same-kind-p form (car entry)))
          ;; The caller can change the bytes or text properties of its result.
          (copy-sequence (cdr entry))
        (let* ((nlre--rx-cache-budget 96)
               (saved (catch 'nlre--rx-uncacheable (nlre--rx-cache-key-form form)))
               (result (nlre--rx-to-string-original form no-group)))
          (when saved
            (when (>= (hash-table-count nlre--rx-cache) 128)
              (clrhash nlre--rx-cache))
            (puthash (cons saved bare) (cons saved (copy-sequence result))
                     nlre--rx-cache))
          result)))))

(defun nlre--install-rx-cache ()
  "Wrap the loaded GNU rx translator with the bounded memo."
  (let ((original (symbol-function 'rx-to-string)))
    (unless (or (eq original nlre--rx-cache-entry) (advice--p original))
      ;; Prepare the GNU body before its public cell holds the wrapper.
      ;; A named call also keeps the ordinary dispatch path on a miss.
      (when (fboundp 'nelisp--fx-register)
        (nelisp--fx-register 'rx-to-string))
      (fset 'nlre--rx-to-string-original original)
      (when (fboundp 'documentation)
        (put 'rx-to-string 'function-documentation (documentation original t)))
      (setq nlre--rx-cache (make-hash-table :test 'equal)
            nlre--rx-cache-entry (symbol-function 'nlre--rx-to-string-cached))
      (fset 'rx-to-string nlre--rx-cache-entry))))

;; GNU searches the gap buffer in place (search.c, re_search_2 over the two
;; text segments), so a search costs the distance it scans.  The buffer here
;; is a pair of immutable strings, and a whole-buffer copy per call (once any
;; edit has invalidated the memoized one) made every search O(buffer).  The
;; windowed searches below hand the matcher only the text from one character
;; before the start (for `^' and `\b') to one character past a ceiling CAP (for
;; `$' and `\>'), and widen CAP geometrically while the answer might depend on
;; text beyond it.  A hit is final only when the matcher never declined text
;; past the ceiling (`nlre--cap-refused') and did not end on it. A forward
;; search retries misses below the real limit. An at-point miss only needs
;; a retry if text beyond the ceiling might change the answer.
;; The last window ends at the real limit, where
;; this is the exact whole-text search of before.

(defun nlre--window-memo (pmin pmax)
  "Return a valid whole-buffer text snapshot for the accessible bounds."
  (let ((buffer (and (boundp 'nelisp--current-buffer) nelisp--current-buffer)))
    (when (and (= pmin 1) buffer (not nlre--cap-track)
               (nlre--nat-layout-ok buffer)
               (= pmax (1+ (aref buffer 14))))
      (let ((memo (aref buffer 15)))
        (when (and memo (= (car memo) (aref buffer 11)))
          (cdr memo))))))

(defun nlre--window-starter-text (regexp pmin pmax)
  "Return the buffer snapshot for a multibyte starter scan, or nil."
  (let ((text (nlre--window-memo pmin pmax)))
    (when (and text (multibyte-string-p text)
               (not search-spaces-regexp)
               (or (not case-fold-search)
                   (not (nlre--search-translate-table regexp text))))
      (let* ((nlre--translate-table nil)
             (compiled (nlre--compiled-pattern regexp)))
        (when (and (not (aref compiled 2))
                   (nlre--starter-program compiled case-fold-search))
          text)))))

(defun nlre--window-syntax-substring (start end)
  "Copy the buffer window, keeping properties when it contains syntax."
  (if (text-property-not-all start end (quote syntax-table) nil)
      (buffer-substring start end)
    (buffer-substring-no-properties start end)))

(defun nlre--window-search (regexp base limit pmin pmax first at-point)
  "Search the buffer for REGEXP from BASE; match ends no later than LIMIT.
PMIN and PMAX bound the accessible text.  With AT-POINT only a match
starting at BASE counts (`looking-at').  FIRST is the first window's span.
On success `nlre--last-caps' holds buffer positions and the result is
non-nil; the caller owns `nlre--last-buffer' and restoring match data."
  (let* ((nlre--buffer-point-position (- base (max pmin (1- base))))
         (property-sensitive (and (bound-and-true-p parse-sexp-lookup-properties)
                                  (nlre--syntax-properties-needed-p regexp)))
         (text (unless (or at-point property-sensitive)
                 (nlre--window-starter-text regexp pmin pmax))))
    (if text
        (when (nlre--string-match-lisp-1 regexp text (1- base) (1- limit))
          (nlre--caps-offset 1)
          t)
      (let* ((wb (max pmin (1- base)))
             (span first)
             ;; The matcher only needs the text unless syntax properties
             ;; can affect a boundary. Match-string reads the live buffer.
             (read-window
              (if (eq nlre--buffer-substring-function #'buffer-substring)
                  (if property-sensitive
                      #'nlre--window-syntax-substring
                    #'buffer-substring-no-properties)
                nlre--buffer-substring-function))
             (cap (min limit (+ base span)))
             (result nil) (done nil))
        (while (not done)
          (let* ((last (>= cap limit))
                 (text (funcall read-window wb (min pmax (1+ cap))))
                 (nlre--cap-track (not last))
                 (nlre--cap-refused nil)
                 (hit (if at-point
                          (let ((caps (nlre--match-at regexp text (- base wb) (- cap wb))))
                            (when caps (setq nlre--last-caps caps) t))
                        (nlre-string-match regexp text (- base wb) (- cap wb)))))
            (if (and hit
                     (or last
                         (and (not nlre--cap-refused)
                              (< (nlre-match-end 0) (- cap wb)))))
                (setq result t done t)
              (if (or last (and at-point (not hit) (not nlre--cap-refused)))
                  (setq done t)
                (setq span (* span nlre--window-growth)
                      cap (min limit (+ base span)))))))
        (when result (nlre--caps-offset wb))
        result))))

;; GNU propertizes lazily when a match reads syntax past
;; `syntax-propertize--done'.  The native matcher cannot call Lisp, so a
;; compiled program which reads syntax (flag bits 48) answers `syntax' while
;; text is pending, and the caller takes the wrapper, which propertizes far
;; enough before matching.  A match without such a program tests in the same
;; way before the Lisp matcher.
(defvar nlre--syntax-text-cache (make-hash-table :test 'equal)
  "Regexp snapshot -> `yes' or `no': whether its text can read syntax.
The key is a private copy, so a mutated regexp string is examined again.")

(defun nlre--syntax-pending (regexp)
  "The pending propertization position when REGEXP reads syntax, else nil.
The answer about the text of REGEXP is remembered; the pending position
depends on the buffer and is asked every time."
  (let ((pending (and (fboundp 'nelisp--syntax-pending-propertize)
                      (nelisp--syntax-pending-propertize))))
    (and pending (stringp regexp)
         (let ((known (gethash regexp nlre--syntax-text-cache)))
           (unless known
             (setq known
                   (if (or (string-search "\\s" regexp) (string-search "\\S" regexp)
                           (string-search "\\w" regexp) (string-search "\\W" regexp)
                           (string-search "\\b" regexp) (string-search "\\B" regexp)
                           (string-search "\\<" regexp) (string-search "\\>" regexp)
                           (string-search "\\_" regexp) (string-search "[:space:]" regexp)
                           (string-search "[:word:]" regexp))
                       'yes 'no))
             ;; A new table: `clrhash' is slow in this runtime.
             (when (>= (hash-table-count nlre--syntax-text-cache) 1000)
               (setq nlre--syntax-text-cache (make-hash-table :test 'equal)))
             (puthash (copy-sequence regexp) known nlre--syntax-text-cache))
           (eq known 'yes))
         pending)))

(defun nlre--syntax-step-backward (regexp)
  "Propertize for a backward search of REGEXP from point.
A backward match reads nothing past point, so one step serves."
  (let ((pending (nlre--syntax-pending regexp))
        (at (min (point) (1- (point-max)))))
    (when (and pending (>= at pending))
      (nelisp--syntax-propertize-step at))))

(defun nlre--nat-pending-advance (pending)
  "Propertize past `nlre--nat-asked'.  Return the new pending position.
PENDING is the old one; a result which did not move means give up."
  (nelisp--syntax-propertize-step (max nlre--nat-asked pending)))

(defun nlre--nat-pending-entry (regexp)
  "The native program for REGEXP on the pending route, or nil."
  (let ((b nelisp--current-buffer)
        (fold (and case-fold-search t)))
    (and b nlre--nat-have (stringp regexp) (> (length regexp) 0)
         (nlre--nat-layout-ok b) (not (aref b 7)) (not (aref b 8))
         (not search-spaces-regexp)
         (or (nlre--nat-program-syn regexp fold)
             (and nlre--nat-cls-enable (nlre--nat-program-cls regexp fold))))))

(defun nlre--nat-pending-search (regexp bound)
  "One forward search from point while text is still to be propertized.
Return t when declined, `pending', nil (no match; nothing moved) or the new
point, with the match data set."
  (let ((entry (and (or (null bound)
                        (and (integerp bound) (>= bound (point))))
                    (nlre--nat-pending-entry regexp))))
    (if (not entry) t
      (let* ((b nelisp--current-buffer)
             (blen (aref b 13))
             (pt (or (aref b 12) (1+ blen)))
             (pmax (1+ (aref b 14)))
             (lim (if bound (min bound pmax) pmax)))
        (if (not (nlre--nat-forward-text b regexp entry pt lim)) t
          (let ((r (nlre--nat-pending-run entry b (1- pt) (1- lim) nil)))
            (if (or (null r) (eq r t) (eq r 'pending)) r
              (let ((np (1+ (aref nlre--nat-caps 1))))
                (unless inhibit-changing-match-data
                  (if (and (eq (cdr entry) 1) (<= r #x1fffffff7ffffffe))
                      (setq nlre--last-caps (+ r #x80000001))
                    (nlre--nat-publish (cdr entry) 1))
                  (setq nlre--last-buffer b))
                (aset b 12 (if (= np (1+ blen)) nil np))
                np))))))))

(defun nlre--nat-pending-looking-at (regexp inhibit-modify pending)
  "`looking-at' on the pending route.  Return t when declined.
PENDING is the current `syntax-propertize--done'."
  (let ((answer 'pending))
    (while (eq answer 'pending)
      (let* ((b nelisp--current-buffer)
             (fold (and case-fold-search t))
             (entry (and b nlre--nat-have (stringp regexp)
                         (nlre--nat-layout-ok b) (not (aref b 7)) (not (aref b 8))
                         (not search-spaces-regexp)
                         (nlre--nat-anchored-program regexp fold))))
        (if (not (and entry (nlre--nat-searchable-text b regexp :probe)))
            (setq answer t)
          (setq answer (nlre--nat-pending-run
                        entry b (1- (or (aref b 12) (1+ (aref b 13))))
                        (aref b 14) t))
          (cond
           ((eq answer 'pending)
            (let ((next (nlre--nat-pending-advance pending)))
              (if (and next (> next pending)) (setq pending next)
                (setq answer t))))
           ((and answer (not (eq answer t)))
            (unless (or inhibit-modify inhibit-changing-match-data)
              (if (and (eq (cdr entry) 1) (< (aref b 14) #x40000000))
                  (setq nlre--last-caps (+ answer #x80000001))
                (nlre--nat-publish (cdr entry) 1))
              (setq nlre--last-buffer b))
            (setq answer 'yes))))))
    answer))

(defun nlre--syntax-looking-at (regexp inhibit-modify)
  "`looking-at' for a buffer with a syntax propertizer."
  (let ((pending (nlre--syntax-pending regexp))
        (nlre--syntax-trying t))
    (when (and pending (< pending (min (point-max) (+ (point) 512))))
      (setq pending (nelisp--syntax-propertize-step (max (point) pending))))
    (let ((native (if pending
                      (nlre--nat-pending-looking-at regexp inhibit-modify pending)
                    t)))
    (if (not (eq native t)) (eq native 'yes)
    (if (not pending) (nlre--looking-at regexp inhibit-modify)
      (let* ((caps nlre--last-caps)
             (buffer nlre--last-buffer)
             (value (nlre--looking-at regexp inhibit-modify)))
        ;; A match which reached unpropertized text is matched again.
        (while (and value pending
                    (not (or inhibit-modify inhibit-changing-match-data))
                    (>= (match-end 0) pending))
          (let ((end (match-end 0)))
            (setq nlre--last-caps caps nlre--last-buffer buffer
                  pending (nelisp--syntax-propertize-step end)
                  value (nlre--looking-at regexp inhibit-modify))))
        value))))))

(defun nlre--syntax-search-forward (regexp bound noerror count)
  "`re-search-forward' for a buffer with a syntax propertizer.
The native pending route stops where it needs unknown syntax.  Otherwise a
match which ends in propertized text stands, else propertize to its end, or
twice as far from point when there is none, and search again."
  (let ((nlre--syntax-trying t)
        (pending (nlre--syntax-pending regexp))
        (origin (point))
        ;; The search itself rejects a bad bound.
        (limit (cond ((integerp bound) (min (point-max) bound))
                     ((and (markerp bound) (marker-position bound))
                      (min (point-max) (marker-position bound)))
                     (t (point-max))))
        (native (or (null count) (eq count 1)))
        (answered nil)
        (result nil))
    (when (and pending (< pending (min limit (+ origin 512))))
      (setq pending (nelisp--syntax-propertize-step (max origin pending))))
    (while (and pending (or (< pending limit) (and native (= pending limit))))
      (let ((r (if native (nlre--nat-pending-search regexp bound) t)))
        (cond
         ((eq r 'pending)
          (let ((next (nlre--nat-pending-advance pending)))
            (goto-char origin)
            (when (and next (<= next pending)) (setq native nil))
            (setq pending next)))
         ((not (eq r t)) (setq answered t result r pending nil))
         (t
          (setq native nil)
          (when (< pending limit)
            (let ((caps nlre--last-caps) (buffer nlre--last-buffer)
                  (end (nlre--re-search-forward-cls regexp bound t count)))
              (if (and end (< end pending))
                  (setq answered t result end pending nil)
                (goto-char origin)
                (setq nlre--last-caps caps nlre--last-buffer buffer
                      pending (nelisp--syntax-propertize-step
                               (if end (max end pending)
                                 (min (1- limit)
                                      (+ pending (- pending origin)))))))))))))
    (cond
     (result result)
     ((not answered) (nlre--re-search-forward-cls regexp bound noerror count))
     ((null noerror) (signal 'search-failed (list regexp)))
     ((eq noerror t) nil)
     (t (goto-char limit) nil))))

(defun nlre--looking-at (regexp &optional inhibit-modify)
  (cond
   ((and nlre--nat-bol-rejection (null search-spaces-regexp)
         (equal regexp nlre--nat-bol-rejection) (not (bolp))) nil)
   ((or inhibit-modify inhibit-changing-match-data)
    (let ((saved nlre--last-caps) (saved-buffer nlre--last-buffer))
      (prog1 (nlre--looking-at-1 regexp)
        (setq nlre--last-caps saved nlre--last-buffer saved-buffer))))
   (t (nlre--looking-at-1 regexp))))

(defun nlre--looking-at-1 (regexp)
  (let ((r (if nlre--nat-have (nlre--nat-looking-at regexp) t)))
    (cond ((eq r t) (nlre--looking-at-lisp regexp))
          ((eq r 'yes) t)
          ;; The caller restores the match data when it must not change.
          ;; The one other non-nil answer is `syntax'.
          (r (nlre--syntax-looking-at regexp nil)))))

(defun nlre--looking-at-lisp (regexp)
  ;; The native entry declines anything but a string, so the check costs only this path.
  (unless (stringp regexp) (signal 'wrong-type-argument (list 'stringp regexp)))
  (if (and syntax-propertize-function
           (< syntax-propertize--done (point-max))
           parse-sexp-lookup-properties
           (not nlre--syntax-trying))
      (nlre--syntax-looking-at regexp nil)
  (let* ((nlre--inhibit-search-fastmap t) (old-caps nlre--last-caps)
         (old-buffer nlre--last-buffer)
         (base (funcall nlre--point-function))
         (pmax (funcall nlre--point-max-function))
         (pmin (funcall nlre--point-min-function)))
    (if (nlre--window-search regexp base pmax pmin pmax 128 t)
        (progn
          (setq nlre--last-buffer (funcall nlre--current-buffer-function))
          t)
      (setq nlre--last-caps old-caps
            nlre--last-buffer old-buffer)
      nil))))

(defvar nlre--bsr-memo nil
  "(REGEXP TRIVIAL . REVERSED-LITERAL-CHARS) for the last regexp analysed.")

(defun nlre--bsr-analyze (regexp)
  (let ((position 0) (size (length regexp)) (trivial t) literal)
    (while (and trivial (< position size))
      (let ((character (aref regexp position)))
        (cond ((memq character '(?. ?* ?+ ?? ?\[ ?^ ?$))
               (setq trivial nil))
              ((= character ?\\)
               (setq position (1+ position))
               (when (or (>= position size)
                         (memq (aref regexp position)
                               '(?| ?\( ?\) ?` ?' ?b ?B ?< ?> ?w ?W ?s ?S
                                 ?= ?{ ?} ?_ ?c ?C ?1 ?2 ?3 ?4 ?5 ?6 ?7 ?8 ?9)))
                 (setq trivial nil))
               (when trivial (setq character (aref regexp position)))))
        (when trivial (push character literal)))
      (setq position (1+ position)))
    (cons (copy-sequence regexp) (cons trivial literal))))

(defun nlre--buffer-search-regexp (regexp)
  "Adapt GNU's trivial-regexp buffer entry to the buffer's byte kind.
GNU search.c:1109-1137,1315-1343,1533 routes this case through the
non-regexp searcher, which converts the pattern before case translation.
The scan of REGEXP is memoized: it depends only on the pattern's text."
  (if (or (not (stringp regexp))
          (and (boundp 'search-spaces-regexp) search-spaces-regexp))
      regexp
    (let ((memo nlre--bsr-memo))
      (unless (and memo (string= regexp (car memo)))
        (setq memo (nlre--bsr-analyze regexp) nlre--bsr-memo memo))
      (if (not (car (cdr memo)))
          regexp
        (let ((multibyte (if (fboundp 'nelisp--buffer-multibyte-p)
                             (nelisp--buffer-multibyte-p (funcall nlre--current-buffer-function))
                           enable-multibyte-characters)))
          (if (eq (multibyte-string-p regexp) multibyte) regexp
            ;; GNU's non-regexp path unquotes before byte conversion.  Quote
            ;; its result because this adapter then enters the regexp engine.
            (let* ((text (apply #'string (reverse (cdr (cdr memo)))))
                   (converted (if multibyte (string-to-multibyte text)
                                (apply #'unibyte-string
                                       (mapcar (lambda (character) (logand character 255))
                                               (append text nil)))))
                   (quoted (regexp-quote converted)))
              (if multibyte (string-to-multibyte quoted)
                (apply #'unibyte-string (append quoted nil))))))))))

(defun nlre--marker-bound (marker)
  "The search bound at MARKER, as GNU's CHECK_FIXNUM_COERCE_MARKER.
The native routes take numbers only."
  (or (marker-position marker)
      (signal 'error (list "Marker does not point anywhere"))))

(defun nlre--re-search-forward (regexp &optional bound noerror count)
  "`re-search-forward': GNU's `search_command' (search.c) forward.\nOne forward repetition -- the common case -- is the native matcher's when it\ntakes the pattern; everything else, including what it declines, is\n`nlre--re-search-forward-lisp'."
  (when (markerp bound) (setq bound (nlre--marker-bound bound)))
  (if inhibit-changing-match-data
      (let
	  ((inhibit-changing-match-data nil)
	   (nlre--last-caps nlre--last-caps)
	   (nlre--last-buffer nlre--last-buffer))
	(nlre--re-search-forward regexp bound noerror count))
    (let
	((r
	  (if (and nlre--nat-have (or (null count) (eq count 1)))
	      (nlre--nat-bsearch regexp bound noerror nil)
	    t)))
      (if (eq r t)
	  (let ((late (if (and nlre--nat-have (or (null count) (eql count 1)))
	                  (nlre--nat-bsearch-late regexp bound noerror)
	                t)))
	    (if (eq late t)
	        (nlre--re-search-forward-lisp regexp bound noerror count)
	      late))
	r))))

(defun nlre--re-search-forward-cls
    (regexp &optional bound noerror count)
  "`re-search-forward' with class atoms (\\w \\sC ...) on the native matcher.\n`nlre--re-search-forward' with `nlre--nat-bsearch-cls' tried between the plain\nnative attempt and the Lisp path.  The public name and the direct callers use\nthis one; `nlre--re-search-forward' stays because its native row is harvested."
  (when (markerp bound) (setq bound (nlre--marker-bound bound)))
  (if inhibit-changing-match-data
      (let
	  ((inhibit-changing-match-data nil)
	   (nlre--last-caps nlre--last-caps)
	   (nlre--last-buffer nlre--last-buffer))
	(nlre--re-search-forward-cls regexp bound noerror count))
    (let
	((r
	  (if (and nlre--nat-have (or (null count) (eq count 1)))
	      (nlre--nat-bsearch regexp bound noerror nil)
	    t)))
      (when
	  (and (eq r t) nlre--nat-have nlre--nat-cls-enable
	       (or (null count) (eq count 1)))
	(setq r (nlre--nat-bsearch-cls regexp bound noerror)))
      (if (eq r t)
	  (let ((late (if (and nlre--nat-have (or (null count) (eql count 1)))
	                  (nlre--nat-bsearch-late regexp bound noerror)
	                t)))
	    (cond
	     ((eq late t)
	      ;; No native program answered; it may still read syntax.
	      (if (and syntax-propertize-function
	               (< syntax-propertize--done (point-max))
	               parse-sexp-lookup-properties
	               (not nlre--syntax-trying)
	               (or (null count) (and (integerp count) (> count 0))))
	          (nlre--syntax-search-forward regexp bound noerror count)
	        (nlre--re-search-forward-lisp regexp bound noerror count)))
	     ((eq late 'syntax)
	      (nlre--syntax-search-forward regexp bound noerror count))
	     (t late)))
	(if (eq r 'syntax)
	    (nlre--syntax-search-forward regexp bound noerror count)
	  r)))))

(defvar nlre--category-bmp-memo nil
  "Category set objects cached for one table and char-table write epoch.")

(defun nlre--category-bmp-sets (table)
  "Return TABLE’s category-set cache through the CJK unified block.
Higher characters use the live char-table without a dense cache slot."
  ;; Cache the objects, so a raw `aset' on a category bool-vector remains live.
  (let ((memo nlre--category-bmp-memo)
        (epoch (nlre--ct-epoch)))
    (if (and memo (eq (aref memo 0) table) (= (aref memo 1) epoch))
        (aref memo 2)
      (let ((sets (make-vector #xa000 nil)))
        (setq nlre--category-bmp-memo (vector table epoch sets))
        sets))))

(defun nlre--category-start-p (character category negated table translate)
  "Whether GNU's folding fastmap admits a category match at CHARACTER."
  ;; regex-emacs.c builds the ASCII category fastmap without translation.
  ;; re_search_2 consults it with the translated character's leading byte.
  ;; The matcher still tests the original character after that start filter.
  (or (and (null translate) (>= character 128)
           (/= character #x017f) (/= character #x212a))
      (let ((folded (nlre--translate-char character translate)))
        (or (= character folded) (>= folded 128)
            (not (eq (aref (aref table folded) category) negated))))))

(defun nlre--category-buffer-plus (regexp origin limit noerror)
  "Search one greedy, nonempty category run in the current buffer."
  ;; Resolve the reader once so the loop uses an admitted bytecode call.
  (let ((read-character (symbol-function 'char-after))
        (table (category-table))
        (category (aref regexp 2))
        (negated (eq (aref regexp 1) ?C))
        (translate (and case-fold-search (nlre--current-translate-table)))
        (start origin))
    (while (and (< start limit)
                (let ((character (funcall read-character start)))
                  (or (eq (aref (aref table character) category) negated)
                      (and case-fold-search
                           (not (nlre--category-start-p character category negated table translate))))))
      (setq start (1+ start)))
    (if (< start limit)
        (let ((end (1+ start)))
          (while (and (< end limit)
                      (not (eq (aref (aref table (funcall read-character end)) category) negated)))
            (setq end (1+ end)))
          (unless inhibit-changing-match-data
            (setq nlre--last-caps (vector (cons start end))
                  nlre--last-buffer (funcall nlre--current-buffer-function)))
          (funcall nlre--goto-char-function end)
          end)
      (cond ((null noerror) (signal 'search-failed (list regexp)))
            ((eq noerror t) nil)
            (t (funcall nlre--goto-char-function limit) nil)))))

(defvar nlre--category-run-programs (make-vector 512 nil)
  "Native programs for one nonempty category run, keyed by mnemonic, sign and fold.")

(defun nlre--category-run-program (category negated fold)
  (let ((index (+ category (if negated 128 0) (if fold 256 0))))
    (or (aref nlre--category-run-programs index)
        (aset nlre--category-run-programs index
              (cons (concat (nlre--nat-words-string
                             (list 2 1 2048 nlre--nat-header 0))
                            (make-string 128 0)
                            (nlre--nat-words-string
                             (list category (if negated 1 0) (if fold 1 0))))
                    1)))))

(defvar nlre--category-gap-scratch nil
  "Reusable 24-byte descriptor for the non-backtracking category program.")

(defun nlre--category-run-native (program buffer text origin limit table sets)
  "Run PROGRAM with its live category TABLE and category SETS cache."
  (let ((caps nlre--nat-caps) (gap (eq text buffer)))
    (if (<= (length caps) 460) t
      (aset caps 2 table)
      (aset caps 3 sets)
      (unless gap (aset caps 460 buffer))
      (unwind-protect
          (nelisp--rx-exec
           (car program) text (1- origin) (1- limit) nil caps
           (and gap (or nlre--category-gap-scratch
                        (setq nlre--category-gap-scratch (make-string 24 0)))))
        (aset caps 2 -1)
        (aset caps 3 -1)
        (unless gap (aset caps 460 -1))))))

(defun nlre--category-run-lisp (regexp origin limit noerror buffer text table translate)
  "Search for a category run in TEXT when its native scanner declines."
  (let ((sets (nlre--category-bmp-sets table))
        (category (aref regexp 2))
        (negated (eq (aref regexp 1) ?C))
        (index (1- origin)) (stop (1- limit)) start (scanning t))
    (while (and scanning (< index stop))
      (let* ((character (aref text index))
             (set (if (< character #xa000)
                      (or (aref sets character)
                          (aset sets character (aref table character)))
                    (aref table character))))
        (if (or (eq (aref set category) negated)
                (and (not start) case-fold-search
                     (not (nlre--category-start-p character category negated table translate))))
            (if start (setq scanning nil) (setq index (1+ index)))
          (unless start (setq start index))
          (setq index (1+ index)))))
    (cond
     (start
      (let ((end (1+ index)))
        (unless inhibit-changing-match-data
          (setq nlre--last-caps (vector (cons (1+ start) end))
                nlre--last-buffer buffer))
        (funcall nlre--goto-char-function end)
        end))
     ((null noerror) (signal 'search-failed (list regexp)))
     ((eq noerror t) nil)
     (t (funcall nlre--goto-char-function limit) nil))))

(defun nlre--category-buffer-plus-cached (regexp origin limit noerror)
  "Search a category run over the live gap buffer."
  (let* ((buffer nelisp--current-buffer)
         (text (and nlre--nat-have buffer
                    (or (eq nlre--nat-layout t) (nlre--nat-layout-ok buffer))
                    (not (aref buffer 3)) buffer))
         (table (and text (category-table)))
         (translate (and table case-fold-search (nlre--current-translate-table)))
         (result
          (if (and (null translate) table (char-table-p table))
              (nlre--category-run-native
               (nlre--category-run-program (aref regexp 2) (eq (aref regexp 1) ?C)
                                           case-fold-search)
               buffer text origin limit table (nlre--category-bmp-sets table))
            t)))
    (cond
     ((eq result t)
      (nlre--category-buffer-plus regexp origin limit noerror))
     (result
      (let ((end (1+ (logand result #x7fffffff))))
        (unless inhibit-changing-match-data
          ;; Both positions in RESULT are zero based. The buffer search
          ;; and its public registers use one-based positions.
          (setq nlre--last-caps (+ result #x80000001)
                nlre--last-buffer buffer))
        (if (or (aref buffer 7) (aref buffer 8))
            (funcall nlre--goto-char-function end)
          (aset buffer 12 (unless (= end (1+ (aref buffer 13))) end)))
        end))
     ((null noerror) (signal 'search-failed (list regexp)))
     ((eq noerror t) nil)
     (t (funcall nlre--goto-char-function limit) nil))))

(defvar nlre--category-suffix-memo nil
  "Private pattern snapshot and plan for a category followed by literal text.")

(defun nlre--category-suffix-plan (regexp)
  "Describe REGEXP's category prefix and caseless suffix, or return nil.
REGEXP starts with a category escape. The suffix must consist entirely
of characters that have no regexp meaning or built-in case partners."
  (let ((memo nlre--category-suffix-memo))
    (if (and memo (equal (car memo) regexp)) (cdr memo)
      (let* ((repeat (eq (aref regexp 3) ?+))
             (begin (if repeat 4 3))
             (i begin) (n (length regexp)))
        (while (and (< i n) (nlre--nat-caseless-p (aref regexp i)))
          (setq i (1+ i)))
        (let ((plan (and (> i begin) (= i n)
                         (vector (aref regexp 2) (eq (aref regexp 1) ?C)
                                 repeat (substring-no-properties regexp begin)))))
          (setq nlre--category-suffix-memo (cons (copy-sequence regexp) plan))
          plan)))))

(defun nlre--category-buffer-suffix (regexp origin limit noerror)
  "Search a category followed by a caseless literal, or return t to decline."
  (let ((plan (nlre--category-suffix-plan regexp))
        (buffer nelisp--current-buffer))
    (if (or (null plan) (null buffer)
            (not (or (eq nlre--nat-layout t) (nlre--nat-layout-ok buffer)))
            (and case-fold-search (nlre--current-translate-table)))
        t
      (let* ((whole (and (= limit (1+ (aref buffer 14)))
                         (not (aref buffer 7)) (not (aref buffer 8))))
             (base (if whole 1 origin))
             (text (if whole (nlre--nat-buffer-text buffer t)
                     (buffer-substring-no-properties origin limit)))
             (first (- origin base)) (stop (- limit base))
             (needle (aref plan 3)) (width (length needle))
             (table (category-table)) (category (aref plan 0))
             (negated (aref plan 1)) (repeat (aref plan 2))
             (split (and (<= (+ first 1 width) stop)
                         (nlre--literal-search needle text (1+ first))))
             start)
        ;; A literal occurrence is reachable only when the preceding
        ;; character has the category. Every start in that run can reach
        ;; the occurrence, so recover the earliest start and try it once.
        (while (and split (<= (+ split width) stop) (null start))
          (let ((previous (1- split)))
            (if (eq (aref (aref table (aref text previous)) category) negated)
                (setq split (nlre--literal-search needle text (1+ split)))
              (setq start previous)
              (when repeat
                (while (and (> start first)
                            (not (eq (aref (aref table (aref text (1- start))) category)
                                     negated)))
                  (setq start (1- start))))
              ;; Only ASCII, long s, and the Kelvin sign can fold into the
              ;; ASCII fastmap with the default translation.
              (when (and case-fold-search (<= (aref text start) #x212a))
                (while (and (< start split)
                            (not (nlre--category-start-p (aref text start)
                                                         category negated table nil)))
                  (setq start (1+ start)))
                (when (= start split)
                  (setq start nil
                        split (nlre--literal-search needle text (1+ split))))))))
        (cond
         (start
          (when repeat
            ;; Greediness can move the split only within the same category
            ;; run. Test the gap to each later literal occurrence once.
            (let ((scan split)
                  (next (nlre--literal-search needle text (1+ split))))
              (while (and next (<= (+ next width) stop))
                (while (and (< scan next)
                            (not (eq (aref (aref table (aref text scan)) category)
                                     negated)))
                  (setq scan (1+ scan)))
                (if (< scan next) (setq next nil)
                  (setq split next
                        next (nlre--literal-search needle text (1+ split)))))))
          (let ((end (+ base split width)))
            (unless inhibit-changing-match-data
              (setq nlre--last-caps (vector (cons (+ base start) end))
                    nlre--last-buffer buffer))
            (if whole
                (aset buffer 12 (unless (= end (1+ (aref buffer 13))) end))
              (funcall nlre--goto-char-function end))
            end))
         ((null noerror) (signal 'search-failed (list regexp)))
         ((eq noerror t) nil)
         (t (funcall nlre--goto-char-function limit) nil))))))

(defun nlre--re-search-forward-lisp (regexp &optional bound noerror count)
  ;; libcomp: GNU `search_command' (search.c), in its order.  COUNT is
  ;; checked as a fixnum before REGEXP is checked as a string.  The
  ;; direction is COUNT's sign, so a negative COUNT is the backward search
  ;; (`re-search-backward' is the same command with the direction negated).
  ;; COUNT 0 still checks BOUND against the direction it would have (N = 0
  ;; is not > 0, so a BOUND after point is on the wrong side), then
  ;; `search_buffer' sets the match data to the empty match at point and
  ;; nothing moves.  Probed on Emacs 31.1: (re-search-forward "b" 4 t 0)
  ;; with point 2 signals "Invalid search bound (wrong side of point)",
  ;; with bound 1 it answers 2 and leaves the match data (2 2).
  (unless (or (null count) (fixnump count))
    (signal 'wrong-type-argument (list 'fixnump count)))
  (unless (stringp regexp)
    (signal 'wrong-type-argument (list 'stringp regexp)))
  (cond
   ((and count (< count 0))
    (nlre--re-search-backward regexp bound noerror (- count)))
   ((eq count 0)
    (when (markerp bound) (setq bound (nlre--marker-bound bound)))
    (when (and bound (not (integerp bound)))
      (signal 'wrong-type-argument (list 'integer-or-marker-p bound)))
    (let ((pt (funcall nlre--point-function)))
      (when (and bound (> bound pt))
        (signal 'error (list "Invalid search bound (wrong side of point)")))
      (setq nlre--last-caps (vector (cons pt pt))
            nlre--last-buffer (funcall nlre--current-buffer-function))
      pt))
   (t
    ;; 2) BOUND on the wrong side of point signalled nothing at all here
    ;;    (`re-search-backward' already has the mirror-image check for
    ;;    its own direction) -- real Emacs signals plain `error'
    ;;    "Invalid search bound (wrong side of point)" UNCONDITIONALLY,
    ;;    even under NOERROR t (NOERROR only covers a search that fails
    ;;    to match, not an invalid BOUND).  A BOUND past `point-max' is
    ;;    fine (Emacs just clamps it via `point-max' below, same as this
    ;;    function already did before this comment).
    ;; Each buffer primitive is a call into the buffer layer, so fetch point
    ;; and the extent once and track the search start locally between
    ;; repetitions instead of re-reading point after every goto-char.
    (let* ((marker-bound (markerp bound))
           (bound (let ((position (if marker-bound (marker-position bound) bound)))
                    (unless (or (null position) (integerp position))
                      (signal 'wrong-type-argument (list 'integer-or-marker-p position)))
                    position))
           (origin (funcall nlre--point-function))
           (pmax (funcall nlre--point-max-function))
           (pmin (funcall nlre--point-min-function))
           (left (or count 1)) (limit (if bound (min bound pmax) pmax)) (result t)
           (found nil) (good nil)
           (base origin))
      (when (and bound (< bound origin))
        (signal 'error (list "Invalid search bound (wrong side of point)")))
      ;; A complete string window can prepare a plain multibyte program
      ;; even when its buffer search had a marker limit. Reuse that program
      ;; on the accessible buffer after resolving the live marker.
      (when (and marker-bound nlre--nat-have (= left 1)
                 (multibyte-string-p regexp) (not search-spaces-regexp)
                 (not nlre--cap-track))
        (let* ((cached (if case-fold-search nlre--nat-string-last-fold
                         nlre--nat-string-last))
               (entry (and cached (aref cached 2))))
          (when (and entry (equal regexp (aref cached 1))
                     (nlre--nat-layout-ok nelisp--current-buffer))
            (setq result (nlre--nat-bsearch-narrow
                          entry nelisp--current-buffer regexp bound noerror)))))
      (if (or (not (memq result '(t syntax)))
              (and (>= (length regexp) 4) (= left 1)
                   (eq (aref regexp 0) ?\\)
                   (memq (aref regexp 1) '(?c ?C))
                   (<= 32 (aref regexp 2) 126)
                   enable-multibyte-characters
                   (not search-spaces-regexp) (not nlre--cap-track)
                   (not (eq t (setq result
                                    (if (and (= (length regexp) 4) (eq (aref regexp 3) ?+))
                                        (if (>= (- limit origin) 4096)
                                            (nlre--category-buffer-plus-cached regexp origin limit noerror)
                                          (nlre--category-buffer-plus regexp origin limit noerror))
                                      (nlre--category-buffer-suffix regexp origin limit noerror)))))))
          result
        (let ((prepared-regexp (nlre--buffer-search-regexp regexp))
              (old-caps nlre--last-caps) (old-buffer nlre--last-buffer))
          (while (> left 0)
            (if (null (nlre--window-search prepared-regexp base limit pmin pmax
                                           nlre--window-first nil))
                (setq left 0 result nil)
              (setq nlre--last-buffer (funcall nlre--current-buffer-function))
              (setq found t good nlre--last-caps)
              (setq base (nlre-match-end 0) left (1- left) result base)
              ;; Another repetition follows: leave point where the search
              ;; would have, as before.
              (when (> left 0) (funcall nlre--goto-char-function base))))
          (if result
              (progn (funcall nlre--goto-char-function result) result)
            ;; GNU leaves the match data of the last repetition that succeeded
            ;; when a later one fails (COUNT above 1); none succeeding leaves it.
            (setq nlre--last-caps (if found good old-caps)
                  nlre--last-buffer (if found nlre--last-buffer old-buffer))
            ;; GNU sets point only once the whole search succeeded, so a
            ;; NOERROR t failure (a later repetition of COUNT) leaves it at
            ;; the origin; any other NOERROR moves it to the limit.
            (if noerror
                (progn (funcall nlre--goto-char-function (if (eq noerror t) origin limit)) nil)
              (signal 'search-failed (list regexp))))))))))

(defun nlre--regex-last-match-before (regexp string lower max-end &optional from)
  "Return the rightmost (START . CAPS) match in STRING.
LOWER is the minimum candidate start and MAX-END bounds match consumption.
The full STRING remains visible to anchors and boundary assertions.
FROM, default MAX-END, is the first candidate start tried."
  (let* ((nlre--syntax-table nil)
         (nlre--fold case-fold-search)
         (nlre--translate-table (and case-fold-search
                                      (nlre--search-translate-table regexp string)))
         (compiled (nlre--compiled-pattern regexp))
         (nlre--compiled-class-table (aref compiled 10))
         (nlre--pattern-multibyte (aref compiled 5))
         (nlre--match-end-limit max-end)
         (n (length string))
         (ng (aref compiled 1))
         (nodes (nlre--seq-nodes (aref compiled 0)))
         (caps (make-vector ng nil))
         (pos (or from max-end))
         (result nil))
    (setq nlre--caps caps)
    (while (and (null result) (>= pos lower))
      (when (> ng 1) (nlre--caps-clear caps))
      (let ((end (nlre--match-candidate nodes string pos n)))
        (when end
          (aset caps 0 (cons pos end))
          (setq result (cons pos caps))))
      (setq pos (1- pos)))
    result))

(defun nlre--compiled-match-at-ending (compiled string start end)
  "Return capture vector when COMPILED matches STRING from START to END."
  (let* ((nlre--syntax-table nil)
         (nlre--fold case-fold-search)
         (nlre--translate-table (and case-fold-search
                                      (nlre--current-translate-table)))
         (nlre--pattern-multibyte (aref compiled 5))
         (nlre--match-end-limit end)
         (nodes (nlre--seq-nodes (aref compiled 0)))
         (caps (make-vector (aref compiled 1) nil))
         (nlre--caps caps)
         (match-end (nlre--match-candidate nodes string start (length string))))
    (when (and match-end (= match-end end))
      (aset caps 0 (cons start end))
      caps)))

(defun nlre--window-search-backward (regexp cursor lower pmin pmax)
  "Return the start of the rightmost match of REGEXP at or before CURSOR.
The match must start at or after LOWER and end at or before CURSOR; PMIN and
PMAX bound the accessible text.  `nlre--last-caps' then holds the buffer
positions of the match.  Returns nil, leaving the caps unspecified, if none."
  (let* ((we (min pmax (1+ cursor)))
         (span nlre--window-first)
         (hi cursor) (result nil) (done nil))
    (while (not done)
      (let* ((lo (max lower (- hi span)))
             (wb (max pmin (1- lo)))
             (text (funcall nlre--buffer-substring-function wb we))
             ;; `\=' is the live point, which the search does not move.
             (nlre--buffer-point-position
              (- (funcall nlre--point-function) wb))
             (found (if (and (nlre--boundary-properties-p text)
                             (nlre--syntax-properties-needed-p regexp))
                        (let ((nlre--boundary-properties t)
                              (nlre--string-boundary-context t))
                          (nlre--regex-last-match-before
                           regexp text (- lo wb) (- cursor wb) (- hi wb)))
                      (nlre--regex-last-match-before
                       regexp text (- lo wb) (- cursor wb) (- hi wb)))))
        (cond
         (found
          (setq nlre--last-caps (cdr found))
          (nlre--caps-offset wb)
          (setq result (+ wb (car found)) done t))
         ((<= lo lower) (setq done t))
         (t (setq hi (1- lo)
                  span (* span nlre--window-growth))))))
    result))

(defun nlre--re-search-backward (regexp &optional bound noerror count)
  "Search backward for REGEXP, preserving full-buffer anchor context.\nThis uses `nlre-string-match' backtracking with a separate match-end ceiling."
  (if inhibit-changing-match-data
      (let
	  ((inhibit-changing-match-data nil)
	   (nlre--last-caps nlre--last-caps)
	   (nlre--last-buffer nlre--last-buffer))
	(nlre--re-search-backward regexp bound noerror count))
    (setq count (or count 1))
    ;; GNU `search_command': COUNT, then REGEXP, then BOUND.  The native
    ;; word builtin falls back here for anything which is not a string.
    (unless (fixnump count)
      (signal 'wrong-type-argument (list 'fixnump count)))
    (unless (stringp regexp)
      (signal 'wrong-type-argument (list 'stringp regexp)))
    (if (= count 0) (nlre--re-search-forward-lisp regexp bound noerror 0)
      (when (and bound (markerp bound))
	(setq bound (nlre--marker-bound bound)))
      (when (and bound (not (integerp bound)))
	(signal 'wrong-type-argument (list 'integer-or-marker-p bound)))
      (let*
	  ((origin (funcall nlre--point-function))
	   (base (funcall nlre--point-min-function))
	   (end (funcall nlre--point-max-function))
	   (direction (if (< count 0) 1 -1))
	   (limit
	    (if bound
		(progn
		  (when
		      (if (> direction 0) (< bound origin)
			(> bound origin))
		    (error
		     "Invalid search bound (wrong side of point)"))
		  (max base (min end bound)))
	      (if (> direction 0) end base))))
	(if (> direction 0)
	    (nlre--re-search-forward-cls regexp limit noerror
					 (- 0 count))
	  (let
	      ((nat
		(if nlre--nat-have
		    (nlre--nat-bsearch-back regexp limit noerror count)
		  t)))
	    (if (not (eq nat t)) nat
	      (when (and syntax-propertize-function
	                 (< syntax-propertize--done (point-max))
	                 parse-sexp-lookup-properties)
	        (nlre--syntax-step-backward regexp))
	      (let*
		  ((prepared-regexp
		    (nlre--buffer-search-regexp regexp))
		   (old-caps nlre--last-caps)
		   (old-buffer nlre--last-buffer) (cursor origin)
		   (remaining count) (failed nil))
		(while (and (> remaining 0) (not failed))
		  (let
		      ((start
			(nlre--window-search-backward prepared-regexp
						      cursor limit
						      base end)))
		    (if start
			(setq cursor start remaining (1- remaining))
		      (setq failed t))))
		(if failed
		    (progn
		      (when (= remaining count)
			(setq nlre--last-caps old-caps
			      nlre--last-buffer old-buffer))
		      (when (< remaining count)
			(setq nlre--last-buffer
			      (funcall nlre--current-buffer-function)))
		      (if noerror
			  (progn
			    (unless (eq noerror t)
			      (funcall nlre--goto-char-function limit))
			    nil)
			(signal 'search-failed (list regexp))))
		  (setq nlre--last-buffer
			(funcall nlre--current-buffer-function))
		  (funcall nlre--goto-char-function cursor))))))))))

;; Public entry points defined here as top-level defuns so the build admits
;; them as byte-code; the build's prelude used to define them as interpreted
;; source (about 14 us per call, a large share of a short `string-match').
;; The callers install them with `fset' under the public names.
;; Short plans for `string-match' and `string-match-p'. An absolute-start
;; literal can finish from ASCII comparisons, as can a case-sensitive
;; unanchored literal. An absolute-start class can prove a miss. The general
;; matcher handles the other cases, including matches needing translation.
;; Plans hold a private pattern snapshot in slot 0 and a kind in slot 1.
;; Kind 1 holds the literal, its ASCII fold, and whole-match captures.
;; Kind 2 holds an ASCII class map. Kind 3 holds an unanchored literal.

(defvar nlre--sm-plans (make-hash-table :test 'equal)
  "Regexp -> prefilter plan, see `nlre--sm-quick'.")

(defvar nlre--sm-search-function
  (if (fboundp 'nelisp--string-search) #'nelisp--string-search #'string-search)
  "Native substring search taking NEEDLE HAYSTACK START.")

(defconst nlre--sm-ascii-classes
  (let ((table nil))
    (dolist (spec '(("alnum" (?0 . ?9) (?A . ?Z) (?a . ?z))
                    ("alpha" (?A . ?Z) (?a . ?z))
                    ("digit" (?0 . ?9))
                    ("xdigit" (?0 . ?9) (?A . ?F) (?a . ?f))))
      (let ((members (make-string 128 ?0)))
        (dolist (range (cdr spec))
          (let ((c (car range)))
            (while (<= c (cdr range))
              (aset members c ?1)
              (setq c (1+ c)))))
        (setq table (cons (cons (concat "\\`[[:" (car spec) ":]]") members) table))))
    table)
  "Anchored single-class regexps whose ASCII membership never depends on a table.")

(defun nlre--sm-plain-p (re from)
  "Non-nil when RE from index FROM holds only ASCII characters with no
regexp syntax in them."
  (let ((i from) (n (length re)) (ok (< from (length re))))
    (while (and ok (< i n))
      (let ((c (aref re i)))
        (when (or (>= c 128) (memq c '(?\\ ?\[ ?\] ?* ?+ ?? ?. ?^ ?$)))
          (setq ok nil)))
      (setq i (1+ i)))
    ok))

(defun nlre--sm-plan (re)
  "Compute, cache and return the prefilter plan of regexp RE."
  (let* ((class (assoc re nlre--sm-ascii-classes))
         (anchored (and (> (length re) 2) (eq (aref re 0) ?\\) (eq (aref re 1) ?`)))
         (plan
          (cond
           (class (vector nil 2 (cdr class) nil))
           ((and anchored (nlre--sm-plain-p re 2))
            (let ((literal (substring-no-properties re 2)))
              (vector nil 1 literal (nlre--ascii-fold-text literal)
                      (vector (cons 0 (length literal))))))
           ((and (not anchored) (nlre--sm-plain-p re 0))
            (vector nil 3 (copy-sequence re) nil))
           (t (vector nil nil nil nil)))))
    (when (>= (hash-table-count nlre--sm-plans) 2000) (clrhash nlre--sm-plans))
    (let ((key (copy-sequence re)))
      (aset plan 0 key)
      (puthash key plan nlre--sm-plans))
    plan))

(defun nlre--sm-prefix (literal string fold)
  "Return nil for mismatch, t for a non-ASCII byte, or the matching length."
  (let ((size (length literal)) (i 0) (answer nil))
    (when (<= size (length string))
      (while (and (< i size) (null answer))
        (let ((c (aref string i)))
          (cond ((>= c 128) (setq answer t))
                ((/= (if (and fold (<= ?A c) (<= c ?Z)) (+ c 32) c)
                     (aref literal i))
                 (setq answer 'miss))
                (t (setq i (1+ i))))))
      (if (= i size) size (eq answer t)))))

(defun nlre--sm-quick (re s)
  "Return capture data, nil for a certain miss, or t to use the matcher."
  (if (or search-spaces-regexp nlre--cap-track)
      t
    (let* ((plan (or (gethash re nlre--sm-plans) (nlre--sm-plan re)))
           (kind (aref plan 1)))
      (cond
       ((eq kind 1)
        (let ((fold case-fold-search))
          (if (< (length plan) 5) t
            (if (and fold (nlre--search-translate-table re s)) t
              (let ((answer (nlre--sm-prefix (aref plan (if fold 3 2)) s fold)))
                (if (integerp answer) (aref plan 4) answer))))))
       ((eq kind 2)
        (let ((table (and case-fold-search (nlre--current-translate-table))))
          (cond ((and table (not (aref table 3))) t)
                ((= (length s) 0) nil)
                (t (let ((c (aref s 0)))
                     ;; An ASCII hit has packed whole-match span [0, 1).
                     (or (>= c 128)
                         (and (eq (aref (aref plan 2) c) ?1) 1)))))))
       ((and (eq kind 3) (not case-fold-search))
        (let* ((literal (aref plan 2))
               (start (funcall nlre--sm-search-function literal s 0)))
          (cond ((null start) nil)
                ;; The low-level substring search returns a byte offset.
                ;; Pack only when byte and character offsets are identical.
                ((and (< start #x40000000) (= (length s) (string-bytes s)))
                 (logior (ash start 31) (+ start (length literal))))
                (t t))))
       (t t)))))

;; Handler dispatch checks its input once, folds no characters, and does not
;; publish the engine's scratch captures as public match data.

(defun nlre--handler-match (regexp filename length)
  "Return the first match start of a file handler regexp."
  (let* ((entry (and nlre--nat-have (not nlre--cap-track)
                     (not search-spaces-regexp)
                     (nlre--nat-program regexp nil nil)))
         ;; This cache publishes only plain programs. Keep the no-capture
         ;; call here so handler checks need neither category setup nor a
         ;; second function boundary on every candidate handler.
         (answer (if entry
                     (nelisp--rx-exec
                      (car entry) filename 0 length (* 2 length) nil
                      (or nlre--nat-scratch
                          (setq nlre--nat-scratch (make-string 3200000 0))))
                   t)))
    (if (eq answer t)
        (let ((case-fold-search nil)
              (nlre--last-caps nlre--last-caps)
              (nlre--last-buffer nlre--last-buffer))
          (nlre-string-match-lisp regexp filename))
      answer)))

(defun nlre--public-string-match-lisp (regexp string start)
  "Match REGEXP on STRING, enabling live string boundary rules.
The empty regexp, which the native matcher declines, matches at START."
  (if (and nlre--nat-have (= (length regexp) 0) (not nlre--cap-track)
           (not search-spaces-regexp))
      (let ((at (or start 0)))
        (setq nlre--last-caps (logior (ash at 31) at))
        at)
    (let ((nlre--string-boundary-context t)
          (nlre--boundary-properties (and (nlre--boundary-properties-p string)
                                           (nlre--syntax-properties-needed-p regexp))))
      (nlre-string-match-lisp regexp string start))))

(defun nlre--entry-compile (re fold)
  "Publish the program of RE for the native entry, which asked for it.
The quick paths answer some regexps without compiling them."
  (aset nlre--entry-string-ring 0 nil)
  (when nlre--nat-have
    (nlre--nat-program re fold nil)
    (if fold
        (setq nlre--nat-string-last-fold nlre--nat-last)
      (setq nlre--nat-string-last nlre--nat-last))))

(defun nlre--category-regexp-p (regexp)
  "Return non-nil when REGEXP contains an unescaped category operator."
  (let ((i 0) (n (length regexp)) found)
    (while (and (< i n) (not found))
      (if (and (eq (aref regexp i) ?\\) (< (1+ i) n))
          (let ((next (aref regexp (1+ i))))
            (if (memq next '(?c ?C))
                (setq found t)
              (setq i (+ i 2))))
        (setq i (1+ i))))
    found))
(defun nlre--string-match-entry (re s &optional start inhibit-modify)
  (setq inhibit-modify (or inhibit-modify inhibit-changing-match-data))
  (unless (stringp re) (signal 'wrong-type-argument (list 'stringp re)))
  (unless (stringp s) (signal 'wrong-type-argument (list 'stringp s)))
  (nlre--check-regexp-size re)
  (let* ((fold (and case-fold-search t))
         (quick (if (or start
                        (and fold
                             (not (and (> (length re) 2) (eq (aref re 0) ?\\)
                                       (eq (aref re 1) ?`)))))
                    t (nlre--sm-quick re s))))
    (if (not (eq quick t))
        (let ((position (and (fixnump quick) (ash quick -31))))
          (unless inhibit-modify
            (when nlre--last-buffer (setq nlre--last-buffer nil))
            (when position
              (aset nlre--nat-caps 0 position)
              (aset nlre--nat-caps 1 (logand quick #x7fffffff)))
            (when (and quick (not (eq quick nlre--last-caps)))
              (setq nlre--last-caps quick)))
          (when (eq re (aref nlre--entry-string-ring 0))
            (nlre--entry-compile re fold))
          (or position (and quick 0)))
      (when start
        (unless (fixnump start)
          (signal 'wrong-type-argument (list 'fixnump start)))
        (when (or (< start (- 0 (length s))) (> start (length s)))
          (signal 'args-out-of-range (list s start)))
        (when (< start 0) (setq start (+ (length s) start))))
      (let ((result (if (and nlre--nat-have (not (nlre--category-regexp-p re)))
                        (nlre--nat-sm re s start nil inhibit-modify fold t)
                      t)))
        (when (eq result t)
          (setq result
                (if inhibit-modify
                    (let ((nlre--last-caps nlre--last-caps)
                          (nlre--last-buffer nlre--last-buffer))
                      (nlre--public-string-match-lisp re s start))
                  (nlre--public-string-match-lisp re s start))))
        (unless inhibit-modify
          (when nlre--last-buffer (setq nlre--last-buffer nil)))
        result))))

(defun nlre--string-match-p-entry (re s &optional start)
  "Match RE against S without changing match data.
This public entry keeps its type checks and start validation here, then
dispatches straight to the native matcher or the non-publishing Lisp path;
it does not bounce through `nlre--string-match-entry'."
  (unless (stringp re) (signal 'wrong-type-argument (list 'stringp re)))
  (unless (stringp s) (signal 'wrong-type-argument (list 'stringp s)))
  (let* ((fold (and case-fold-search t))
         (quick (if (or start
                        (and fold
                             (not (and (> (length re) 2) (eq (aref re 0) ?\\)
                                       (eq (aref re 1) ?`)))))
                    t (nlre--sm-quick re s))))
    (if (not (eq quick t))
        (progn
          (when (eq re (aref nlre--entry-string-ring 0))
            (nlre--entry-compile re fold))
          (cond ((fixnump quick) (ash quick -31))
                (quick 0)))
      (when start
        (unless (fixnump start)
          (signal 'wrong-type-argument (list 'fixnump start)))
        (let ((subject-length (length s)))
          (when (or (< start (- 0 subject-length)) (> start subject-length))
            (signal 'args-out-of-range (list s start)))
          (when (< start 0) (setq start (+ subject-length start)))))
      (let ((result (if nlre--nat-have
                        (nlre--nat-sm re s start nil t fold t)
                      t)))
        (if (eq result t)
            (let ((nlre--last-caps nlre--last-caps)
                  (nlre--last-buffer nlre--last-buffer))
              (nlre--public-string-match-lisp re s start))
          result)))))

(defun nlre--match-string-entry (n &optional str)
  (let ((b (nlre-match-beginning n)) (e (nlre-match-end n)))
    (if (and b e)
        (if str (substring str b e)
          (funcall nlre--buffer-substring-function b e))
      nil)))

;; A case-sensitive search for ASCII text needs no matcher: the first
;; occurrence wholly inside a window is the first occurrence.  Windows are cut
;; from the buffer like `nlre--window-search's, and consecutive ones overlap
;; by the needle length less one so every start is tried once.

(defun nlre--search-forward-window (string bound noerror)
  (when (markerp bound) (setq bound (nlre--marker-bound bound)))
  (when (and bound (not (integerp bound)))
    (signal 'wrong-type-argument (list 'integer-or-marker-p bound)))
  (let* ((pt (funcall nlre--point-function))
         (pmax (funcall nlre--point-max-function))
         (lim (if bound (min bound pmax) pmax))
         (m (length string))
         (from pt)
         (span (max nlre--window-first (* 2 m)))
         (hit nil))
    (when (< lim pt) (error "Invalid search bound (wrong side of point)"))
    (while (and (not hit) (<= (+ from m) lim))
      (let* ((cap (min lim (+ from span)))
             (idx (nlre--literal-search
                   string (funcall nlre--buffer-substring-function from cap) 0)))
        (if idx
            (setq hit (+ from idx))
          (setq from (max (1+ from) (- cap (1- m)))
                span (* span nlre--window-growth)))))
    (cond (hit
           (setq nlre--last-caps (vector (cons hit (+ hit m)))
                 nlre--last-buffer (funcall nlre--current-buffer-function))
           (funcall nlre--goto-char-function (+ hit m))
           (+ hit m))
          ((null noerror) (signal 'search-failed (list string)))
          ((eq noerror t) nil)
          (t (funcall nlre--goto-char-function lim) nil))))

;; `search-forward' is an interpreted closure in the standalone prelude (it sits
;; under `unless fboundp', which the byte-code pass does not see).  Defined here
;; so the build admits it.  Installed only where the prelude's literal-search
;; helper exists.  Case-folded searches take the matcher's folding literal plan.

(defun nlre--search-forward-entry
    (string &optional bound noerror count)
  (if inhibit-changing-match-data
      (let
	  ((inhibit-changing-match-data nil)
	   (nlre--last-caps nlre--last-caps)
	   (nlre--last-buffer nlre--last-buffer))
	(nlre--search-forward-entry string bound noerror count))
    (let
	((r
	  ;; A needle longer than the rest of the buffer cannot match; do
	  ;; not compile it (a 100000-character one exhausts the arena).
	  (cond
	   ((and (stringp string) (or (null count) (eql count 1))
		 (> (length string) (- (point-max) (point))))
	    (nelisp--search-forward-literal string bound noerror))
	   ((and nlre--nat-have (or (null count) (eql count 1)))
	    (nlre--nat-bsearch string bound noerror t))
	   (t t))))
      (if (eq r t)
	  (let ((late (if (and nlre--nat-have (or (null count) (eql count 1)))
	                  (nlre--nat-bsearch-narrowed string bound noerror t)
	                t)))
	    (if (eq late t)
	        (nlre--search-forward-entry-lisp string bound noerror count)
	      late))
	r))))

(defun nlre--search-forward-entry-lisp (string &optional bound noerror count)
  (if (and (stringp string) (or (null count) (eql count 1))
           (> (length string) 0)
           (not case-fold-search)
           (nlre--ascii-text-p string))
      (nlre--search-forward-window string bound noerror)
    (if (and (integerp count) (< count 0))
        (nlre--re-search-backward (regexp-quote string) bound noerror (- count))
      (nlre--re-search-forward (regexp-quote string) bound noerror count))))

;; `set-match-data' was missing from the standalone image (survey2 PARITY:
;; `save-match-data' failed with void-function).  LIST is a flat list of
;; integers or markers in `match-data' order, optionally ending in a buffer.

(defun nlre--set-match-data-entry (list &optional reseat)
  (let* ((first-end (and (not reseat) (consp list) (fixnump (car list))
                         (cdr list)))
         (second-start (and (consp first-end) (cdr first-end)))
         (second-end (and (consp second-start) (cdr second-start)))
         (spans
          (when (and (consp second-end)
                     (>= (car list) 0) (fixnump (car first-end))
                     (fixnump (car second-start)) (>= (car second-start) 0)
                     (fixnump (car second-end)))
            (let ((third-start (cdr second-end)))
              (cond
               ((null third-start)
                (vector (cons (car list) (car first-end))
                        (cons (car second-start) (car second-end))))
               ((and (consp third-start) (fixnump (car third-start))
                     (>= (car third-start) 0) (consp (cdr third-start))
                     (fixnump (cadr third-start)) (null (cddr third-start)))
                (vector (cons (car list) (car first-end))
                        (cons (car second-start) (car second-end))
                        (cons (car third-start) (cadr third-start)))))))))
    (if spans
        (setq nlre--last-caps spans nlre--last-buffer nil)
      (let ((caps nil) (buffer nil) (items list))
        (while (consp items)
          (let ((b (car items)) (e (car (cdr items))))
            (if (bufferp b)
                (setq buffer b items nil)
              (when (markerp b)
                (setq buffer (or (marker-buffer b) buffer)
                      b (or (marker-position b) 0)))
              (when (markerp e) (setq e (or (marker-position e) 0)))
              (setq caps (cons (and b e (or (not (fixnump b)) (>= b 0)) (cons b e))
                               caps)
                    items (cdr (cdr items))))))
        (setq nlre--last-caps (and caps (vconcat (nreverse caps)))
              nlre--last-buffer buffer)
        ;; GNU RESEAT: detach every marker of LIST and overwrite its cell with nil
        ;; (so an 'evaporate caller's markers are unchained at once, not at the
        ;; next collection).
        (when reseat
          (let ((cell list))
            (while (consp cell)
              (when (markerp (car cell))
                (set-marker (car cell) nil)
                (setcar cell nil))
              (setq cell (cdr cell)))))
        nil))))

;; Memo of the native `looking-at' (`nl_la_leaf'): 256 rows of 8 slots,
;; [REGEXP-COPY FOLD PROGRAM KIND ...], and the row the leaf missed.  Each
;; row has a second way, the row with the lowest bit flipped. Four trailing
;; slots retain the last regexp identity, fold, row offset and mutation epoch.

(defvar nlre--la-memo (make-vector 2053 nil))

(defun nlre--la-note (row regexp)
  "Fill memo ROW for REGEXP under the current case folding.
The former occupant of ROW moves to the second way."
  (let ((caps nlre--last-caps) (buffer nlre--last-buffer)
        (fold (and case-fold-search t)))
    (let ((program (car (nlre--nat-anchored-program regexp fold)))
          (base (* row 8)))
      (let ((old (aref nlre--la-memo base)))
        (when (and old
                   (not (and (eq (aref nlre--la-memo (+ base 1)) fold)
                             (equal old regexp))))
          (let ((other (* (if (eq (logand row 1) 0) (1+ row) (1- row)) 8))
                (i 0))
            (while (< i 8)
              (aset nlre--la-memo (+ other i) (aref nlre--la-memo (+ base i)))
              (setq i (1+ i))))))
      (aset nlre--la-memo base (copy-sequence regexp))
      (aset nlre--la-memo (+ base 1) fold)
      (aset nlre--la-memo (+ base 2) program)
      ;; Kind 1 reads no syntax (flag bits 16 and 32), syntax bitmap (64) or
      ;; category (byte 9).  Kind 2 reads syntax, without bitmap or category.
      (aset nlre--la-memo (+ base 3)
            (cond ((null program) 0)
                  ((or (>= (aref program 9) 64)
                       (not (eq (logand (aref program 8) 64) 0)))
                   0)
                  ((eq (logand (aref program 8) 48) 0) 1)
                  (t 2))))
    (setq nlre--last-caps caps nlre--last-buffer buffer)))

(defun nlre--la-call (regexp &optional inhibit-modify)
  "Run the Lisp `looking-at' for a REGEXP the memo lacks, then note it."
  (let ((row (aref nlre--la-memo 2048)))
    (prog1 (nelisp--looking-at-reference regexp inhibit-modify)
      ;; The Lisp path compiles nothing under `search-spaces-regexp', whose
      ;; program would stay in the cache.
      (when (and row nlre--nat-have (not search-spaces-regexp) (stringp regexp))
        (nlre--la-note row regexp)))))

(unless (fboundp 'looking-at)
  (fset 'looking-at (symbol-function 'nlre--looking-at)))

(defun nlre--looking-at-p-entry (regexp)
  "Return non-nil if text after point matches REGEXP, leaving match data alone."
  (unless (stringp regexp)
    (signal 'wrong-type-argument (list 'stringp regexp)))
  (looking-at regexp t))

(unless (fboundp 'looking-at-p)
  (fset 'looking-at-p (symbol-function 'nlre--looking-at-p-entry)))

(unless (fboundp 're-search-forward)
  (fset 're-search-forward (symbol-function 'nlre--re-search-forward-cls)))

(unless (fboundp 're-search-backward)
  (fset 're-search-backward (symbol-function 'nlre--re-search-backward)))

(unless (fboundp 'set-match-data)
  (fset 'set-match-data (symbol-function 'nlre--set-match-data-entry)))

(when (fboundp 'nelisp--search-forward-literal)
  (fset 'search-forward
        (symbol-function (if (fboundp 'nelisp--search-forward-words)
                             'nelisp--search-forward-words
                           'nlre--search-forward-entry))))
(when (fboundp 'nelisp--search-backward-words)
  (fset 'search-backward (symbol-function 'nelisp--search-backward-words)))

;; What the native `search-forward' and `-backward' entries decline.
(defun nelisp--search-forward-reference (string &optional bound noerror count)
  (unless (stringp string)
    (signal 'wrong-type-argument (list 'stringp string)))
  (nlre--search-literal string bound noerror count nil))
(defun nelisp--search-backward-reference (string &optional bound noerror count)
  (unless (stringp string)
    (signal 'wrong-type-argument (list 'stringp string)))
  (nlre--search-literal string bound noerror count t))

(defun nlre--search-boyer-moore-p (pattern)
  "Non-nil when GNU search.c searches PATTERN with `boyer_moore' here.
PATTERN is in the representation of the current buffer.  `boyer_moore'
sets the match data at every occurrence it passes; `simple_search', the
other choice, only once all COUNT of them were found."
  (let ((eqv (and case-fold-search
                  (char-table-extra-slot (current-case-table) 2)))
        (multibyte enable-multibyte-characters)
        (base nil) (ok t) (i 0) (n (length pattern)))
    (while (and ok (< i n))
      (let* ((c (aref pattern i))
             (other (or (and eqv (or (< c 128) (not multibyte)
                                     (multibyte-string-p pattern))
                             (aref eqv c))
                        c))
             (group nil) (more t))
        (cond
         ((not multibyte)
          ;; Every case equivalent has to be ASCII.
          (while (and ok more)
            (cond ((>= other 128) (setq ok nil))
                  ((= other c) (setq more nil))
                  (t (setq other (or (and eqv (aref eqv other)) c))))))
         ((/= other c)
          ;; All equivalents differ in their last byte alone.
          (while (and ok more)
            (cond
             ((< other 128)
              (if (and group (> group 0)) (setq ok nil) (setq group 0)))
             ((>= other #x3fff80) (setq ok nil))
             ((not group)
              (setq group (logand other -64))
              (if (not base) (setq base group)
                (unless (= base group) (setq ok nil))))
             ((/= (logand other -64) group) (setq ok nil)))
            (if (= other c) (setq more nil)
              (setq other (or (aref eqv other) c)))))))
      (setq i (1+ i)))
    ok))

(defun nlre--search-literal (string bound noerror count backward)
  "GNU `search_command' for the literal STRING, BACKWARD non-nil for that way.
A literal search ignores `search-spaces-regexp', takes a multibyte STRING
to a unibyte buffer by the low byte of each character, and leaves the match
data of a failed repetition as the algorithm GNU picks does."
  (let* ((search-spaces-regexp nil)
         (checked (and (stringp string) (or (null count) (fixnump count))))
         (pattern (if (and checked (not enable-multibyte-characters)
                           (multibyte-string-p string)
                           (/= (length string) (string-bytes string)))
                      (apply #'unibyte-string
                             (mapcar (lambda (c) (logand c 255)) string))
                    string))
         (times (if (and checked count) (abs count) 1)))
    (cond
     ((and (eq pattern string) (< times 2))
      (if backward
          (re-search-backward (if (stringp string) (regexp-quote string) string)
                              bound noerror count)
        (nlre--search-forward-entry string bound noerror count)))
     ((= times 0) (search-forward pattern bound noerror 0))
     (t
      (when (and count (< count 0)) (setq backward (not backward)))
      (let ((search (if backward #'search-backward #'search-forward))
            (origin (point))
            (data (match-data t))
            (found t))
        (while (and found (> times 0))
          (setq found (funcall search pattern bound t)
                times (1- times)))
        (if found
            found
          (goto-char origin)
          (unless (nlre--search-boyer-moore-p pattern)
            (set-match-data data))
          (cond
           ((not noerror) (signal 'search-failed (list string)))
           ((eq noerror t) nil)
           (t (goto-char
               (cond ((null bound) (if backward (point-min) (point-max)))
                     (t (max (point-min)
                             (min (point-max)
                                  (if (markerp bound) (marker-position bound)
                                    bound))))))
              nil))))))))

;; ---- regexp-dependent string helpers (built on nlre-string-match) ----

;; A non-metacharacter one-byte separator is a literal split (Doc 201 §5.2).

(unless (fboundp 'nelisp--split-on-char)
  ;; Hosted users do not load the standalone prelude's identical helper.
  (defun nelisp--split-on-char (string char omit-empty)
    (let ((start 0)
          (idx 0)
          (len (length string))
          (parts nil))
      (while (<= idx len)
        (if (or (= idx len) (= (aref string idx) char))
            (let ((part (substring string start idx)))
              (unless (and omit-empty (= (length part) 0))
                (setq parts (cons part parts)))
              (setq start (1+ idx))))
        (setq idx (1+ idx)))
      (nreverse parts))))

(defconst nlre--split-single-byte-metachars '(?. ?* ?+ ?\? ?\[ ?\] ?^ ?$ ?\\)
  "Emacs-regexp metacharacters that make a would-be one-byte SEPARATOR to
`nlre-split-string' unsafe to treat as a plain literal byte.")

;; PERF: SEPARATORS nil (the overwhelmingly common call shape -- every
;; `(split-string STRING)' with no args) used to fall straight into
;; `nlre-split-string--regexp-path' against "[ \f\t\n\r\v]+", a `:plus' of
;; a `:set'.  `nlre-string-match''s leading-char filter only recognizes a
;; bare `:lit', so that path gets none: every rejected character pays a
;; full `nlre--match-list' `:plus'->`:star' rewrite-and-recurse instead of
;; one cheap comparison.  Measured on this tree (Doc 205 split-string
;; follow-up, 2026-09-28): splitting a real ~124-byte "<hex>  /tmp/...\n"
;; line this way cost 100-450 ms, independent of the string's length and
;; driven entirely by how many non-whitespace characters had to be
;; rejected before the first separator -- the same shape of bug already
;; fixed once for `executable-find' (Doc 201 §6.8) and for a literal
;; one-byte SEPARATOR just above.  A plain `aref' scan for the same fixed,
;; small character set answers in microseconds and needs no regexp engine
;; at all.

(defconst nlre--split-whitespace-chars '(?\s ?\f ?\t ?\n ?\r ?\v)
  "Characters `split-string-default-separators' (\"[ \\f\\t\\n\\r\\v]+\")
matches, used by `nlre--split-on-whitespace' to skip the regexp engine
for `split-string' calls with SEPARATORS nil.")

(defun nlre--split-on-whitespace (string)
  "Fast path for `(split-string STRING)' (SEPARATORS nil): split on runs of
`nlre--split-whitespace-chars', always omitting empty fields and trimming
any leading/trailing run -- exactly the SEPARATORS-nil contract, which
forces OMIT-NULLS to t (see `split-string''s docstring).  Also updates the
match data to the last separator run consumed, as `split-string' via
repeated `string-match' calls would."
  (let ((len (length string)) (i 0) (parts nil) (last-sep nil))
    (while (and (< i len) (memq (aref string i) nlre--split-whitespace-chars))
      (setq i (1+ i)))
    (when (> i 0) (setq last-sep (cons 0 i)))
    (while (< i len)
      (let ((start i))
        (while (and (< i len)
                    (not (memq (aref string i) nlre--split-whitespace-chars)))
          (setq i (1+ i)))
        (setq parts (cons (if (and (= start 0) (= i len)) string (substring string start i)) parts))
        (let ((sep-start i))
          (while (and (< i len)
                      (memq (aref string i) nlre--split-whitespace-chars))
            (setq i (1+ i)))
          (when (> i sep-start) (setq last-sep (cons sep-start i))))))
    (when last-sep (setq nlre--last-caps (vector last-sep)))
    (nreverse parts)))

(defun nlre-split-string (string &optional separators omit-nulls)
  "Like `split-string'.  Default SEPARATORS = whitespace run, which also
implies OMIT-NULLS and leading/trailing trim (matching GNU Emacs)."
  (cond
   ((null separators) (nlre--split-on-whitespace string))
   ((and (= (length separators) 1)
         (not (memq (aref separators 0) nlre--split-single-byte-metachars)))
    (nelisp--split-on-char string (aref separators 0) omit-nulls))
   (t (nlre-split-string--regexp-path string separators omit-nulls))))

(defun nlre-split-string--regexp-path (string separators omit-nulls)
  "Split STRING at the matches of the regexp SEPARATORS, as GNU `split-string'.
An empty match splits between characters and leaves the empty first and last
pieces that GNU keeps; the next search starts one character after the last."
  (let ((len (length string)) (next 0) (start 0) (parts nil) sep)
    (while (and (setq sep (nlre-string-match separators string next))
                ;; The matcher has already published a whole-match register.
                (let* ((caps nlre--last-caps)
                       (sep-end (if (fixnump caps)
                                    (logand caps #x7fffffff)
                                  (and caps (< 0 (length caps))
                                       (cdr (aref caps 0))))))
                  (when (or (not omit-nulls) (< start sep))
                    (push (substring string start sep) parts))
                  (setq next (max (1+ next) sep-end) start sep-end)
                  (< start len))))
    (when (or (not omit-nulls) (< start len))
      (push (if (= start 0) string (substring string start)) parts))
    (nreverse parts)))

;; Expand \N, \&, and \\ in string replacements.

(defun nlre--expand-replacement (rep string)
  (let ((i 0) (n (length rep)) (out ""))
    (while (< i n)
      (let ((c (aref rep i)))
        (if (and (eq c ?\\) (< (1+ i) n))
            (let ((d (aref rep (1+ i))))
              (cond
               ((and (>= d ?0) (<= d ?9))
                (let* ((g (- d ?0))
                       (b (nlre-match-beginning g))
                       (e (nlre-match-end g)))
                  (setq out (concat out (if (and b e) (substring string b e) ""))))
                (setq i (+ i 2)))
               ((eq d ?&)
                (setq out (concat out (substring string (nlre-match-beginning 0)
                                                 (nlre-match-end 0))))
                (setq i (+ i 2)))
               (t (setq out (concat out (char-to-string d)))
                  (setq i (+ i 2)))))
          (setq out (concat out (char-to-string c)))
          (setq i (1+ i)))))
    out))

(defun nlre-replace-regexp-in-string (regexp rep string &optional literal subexp start)
  "`replace-regexp-in-string': REP is a string or a function of the match.
Unless LITERAL, \\N / \\& / \\\\ in a string REP are expanded.  SUBEXP
replaces only that group; START omits the first START characters from the
result, as in Emacs."
  (let ((out "") (pos (or start 0)) (len (length string)) (cont t))
    (while (and cont (<= pos len) (nlre-string-match regexp string pos))
      (let* ((mb (nlre-match-beginning 0)) (me (nlre-match-end 0))
             (rb (if subexp (nlre-match-beginning subexp) mb))
             (re (if subexp (nlre-match-end subexp) me))
             (matched (substring string mb me))
             (piece (cond ((not (stringp rep)) (funcall rep matched))
                          (literal rep)
                          (t (nlre--expand-replacement rep string)))))
        ;; Two steps: the byte compiler would fuse nested concats into the
        ;; four-argument opcode the standalone VM does not admit.
        (setq out (concat out (substring string pos rb)))
        (setq out (concat out piece (substring string re me)))
        (cond
         ((= me mb)
          (if (>= mb len) (setq cont nil)
            (setq out (concat out (substring string mb (1+ mb))))
            (setq pos (1+ mb))))
         (t (setq pos me)))))
    (concat out (substring string (min pos len) len))))

;; Source reload must discard entries with the former signature slot layout.

(nlre--compiled-cache-clear)

(provide 'nelisp-stdlib-regexp)
;;; nelisp-stdlib-regexp.el ends here

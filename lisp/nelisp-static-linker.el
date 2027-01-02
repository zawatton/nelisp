;;; nelisp-static-linker.el --- Doc 93 §93.a + §93.b + §93.c static linker  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Doc 93 §93.a — relocation core for the AOT static linker.
;;
;; Consumes relocation markers emitted by Doc 92's macro assembler
;; (`nelisp-asm-x86_64-emit-reloc') and patches the raw byte stream
;; so the result can be handed to Doc 91 ELF writer
;; (`nelisp-elf-write-binary') as the loaded `.text' / `.rodata'
;; bytes.  Three relocation types are supported (= Doc 93 §3.1
;; minimum set):
;;
;;   `pc32'             = R_X86_64_PC32                 (2)
;;                      -- S + A - P, P = section VA + offset + 4.
;;   `abs64'            = R_X86_64_64                   (1)
;;                      -- S + A, 8-byte LE.
;;   `plt32'            = R_X86_64_PLT32                (4)
;;                      -- S + A - P, P = section VA + offset + 4.
;;   `adr-prel-pg-hi21' = R_AARCH64_ADR_PREL_PG_HI21  (275)
;;                      -- page(S + A) - page(P), ADRP immhi:immlo.
;;   `add-abs-lo12-nc'  = R_AARCH64_ADD_ABS_LO12_NC   (277)
;;                      -- (S + A) & 0xFFF into ADD imm12.
;;
;; For ET_EXEC + static link (= AOT scope), `plt32' is
;; semantically identical to `pc32' (= no PLT trampoline needed).
;;
;; §93.a ships the relocation-core slice (= byte-stream patch math +
;; symbol-table struct).  §93.b layers section combine, 2-pass symtab
;; merge, WEAK symbol handling, and the partial driver
;; `nelisp-link-units-2pass' on top.  §93.c adds the top-level
;; orchestrator `nelisp-link-units' that wires the 2-pass driver into
;; Doc 91 `nelisp-elf-write-binary' so a list of compile units is
;; emitted as an executable ELF binary.  §93.c entry points:
;; `nelisp-link--compute-layout' (= section VA layout matching the
;; ELF writer's internal placement), `nelisp-link--export-symtab' (=
;; symtab -> ELF writer `:symbols' plist list), and
;; `nelisp-link-units' (= full driver returning FILE-PATH).
;;
;; Symbol table shape:
;;   (:name S :value VA :size N :section SEC :bind global|local|weak
;;    :type func|object|notype)
;; The shape matches the `:symbols' plist consumed by Doc 91
;; `nelisp-elf-write-binary' so the symtab object can be threaded
;; through the linker into the ELF writer unchanged.
;;
;; Relocation entry shape:
;;   (:offset N :type pc32|abs64|plt32|b26-pc|adr-prel-pg-hi21
;;             |add-abs-lo12-nc :symbol NAME :addend A)
;; Matches the per-entry plist produced by `nelisp-asm-x86_64-emit-
;; reloc' (= `:type' / `:sym' / `:offset' / `:addend'); the `:sym'
;; spelling is accepted as an alias of `:symbol'.  Writer-format AOT
;; PC32/PLT32 addends use the patch-field origin instead; convert those
;; units once with `nelisp-link-unit-from-aot' before static linking.

;;; Code:

(require 'cl-lib)

;; Compile-time-only declarations for sibling writers loaded on demand.
(defvar nelisp-pe--section-alignment)
(defvar nelisp-pe--machine-arm64)
(declare-function nelisp-elf-machine-page-size "nelisp-elf-write" (machine))
(declare-function nelisp-mach-o-write-executable "nelisp-mach-o-write"
                  (file-path sections))
(declare-function nelisp-mach-o-exe-layout "nelisp-mach-o-write"
                  (text-size data-size bss-size
                             &optional machine import-count))
(declare-function nelisp-native-pe-symbols-append "nelisp-native-pe-symbols"
                  (path symtab))
(declare-function nelisp-pe-write-exe-binary "nelisp-pe-write"
                  (file-path spec))
(declare-function nelisp-pe--build-idata "nelisp-pe-write"
                  (idata-rva imports))
(declare-function nelisp-pe--normalize-imports "nelisp-pe-write" (imports))
(declare-function nelisp-pe--buffer-bytes "nelisp-pe-write" (cbuf))
(declare-function nelisp-pe--write-bytes "nelisp-pe-write" (cbuf bytes))
(declare-function nelisp-pe--write-le32 "nelisp-pe-write" (cbuf v))
(declare-function nelisp-pe--make-buffer "nelisp-pe-write" ())
(declare-function nelisp-pe--align-up "nelisp-pe-write" (n align))

(define-error 'nelisp-link-error "nelisp static linker error")
(define-error 'nelisp-link--unresolved-symbol
  "nelisp static linker: unresolved symbol" 'nelisp-link-error)
(define-error 'nelisp-link--rel32-overflow
  "nelisp static linker: rel32 displacement out of range"
  'nelisp-link-error)
(define-error 'nelisp-link--duplicate-symbol
  "nelisp static linker: duplicate STRONG symbol definition"
  'nelisp-link-error)

;; ---- §93.a (1) symbol table ----

(defun nelisp-link-symbol (name value &rest rest)
  "Build a symbol-table entry plist.
NAME is the symbol name (string).  VALUE is its virtual address
(integer).  Optional REST is a plist with keys `:size' (default
0), `:section' (default `text'), `:bind' (default `global'),
`:type' (default `func').  Matches the entry shape consumed by
Doc 91 `nelisp-elf-write-binary'."
  (list :name name
        :value value
        :size (or (plist-get rest :size) 0)
        :section (or (plist-get rest :section) 'text)
        :bind (or (plist-get rest :bind) 'global)
        :type (or (plist-get rest :type) 'func)))

(defun nelisp-link-symtab-make ()
  "Return an empty mutable symbol table (= hash keyed on name)."
  (make-hash-table :test 'equal))

(defun nelisp-link-symtab-add (symtab sym)
  "Insert SYM (= a `nelisp-link-symbol' plist) into SYMTAB.
Returns SYMTAB.  Refuses to overwrite an existing GLOBAL/GLOBAL
collision -- signals `nelisp-link-error'.  WEAK / LOCAL semantics
land in §93.b; here LOCAL is permitted to shadow LOCAL silently
(= unit-mangled keys are caller's responsibility)."
  (let* ((name (plist-get sym :name))
         (existing (gethash name symtab)))
    (when (and existing
               (eq (plist-get existing :bind) 'global)
               (eq (plist-get sym :bind) 'global))
      (signal 'nelisp-link-error
              (list :multiply-defined name)))
    (puthash name sym symtab)
    symtab))

(defun nelisp-link-symtab-lookup (symtab name)
  "Return the symbol-table entry for NAME, or nil if absent."
  (gethash name symtab))

;; ---- §93.a (2) relocation entry ----

(defun nelisp-link-reloc (offset type symbol &optional addend)
  "Build a relocation entry plist.
OFFSET is the patch site (= byte position within the target
section).  TYPE is one of `pc32' / `abs64' / `plt32' / `b26-pc' /
`adr-prel-pg-hi21' / `add-abs-lo12-nc'.  SYMBOL is the referenced
symbol name (string).  ADDEND defaults to 0."
  (unless (memq type '(pc32 abs64 plt32 b26-pc
                             adr-prel-pg-hi21 add-abs-lo12-nc))
    (signal 'nelisp-link-error (list :unknown-reloc-type type)))
  (list :offset offset :type type :symbol symbol
        :addend (or addend 0)))

(defun nelisp-link--reloc-symbol-name (reloc)
  "Return the referenced symbol name for RELOC.
Accepts either `:symbol' (= Doc 93 §93.a shape) or `:sym' (=
assembler-side shape from `nelisp-asm-x86_64-emit-reloc')."
  (or (plist-get reloc :symbol)
      (plist-get reloc :sym)))

;; ---- §93.a (3) byte-stream patch primitives ----

(defun nelisp-link--ensure-mutable (bytes)
  "Return a fresh mutable vector copy of BYTES.
Accepts either a unibyte-string or a vector input.  The caller
mutates the result; the input is left untouched."
  (let* ((n (length bytes))
         (v (make-vector n 0))
         (i 0))
    (while (< i n)
      (aset v i (if (stringp bytes) (aref bytes i) (aref bytes i)))
      (setq i (1+ i)))
    v))

(defun nelisp-link--patch-le32 (vec pos value)
  "Write VALUE as 4-byte little-endian into VEC at POS.
VALUE may be negative (signed).  Two's-complement is encoded via
`logand' against #xff per byte, so `(-4)' becomes
`FC FF FF FF'."
  (let ((i 0))
    (while (< i 4)
      (aset vec (+ pos i) (logand (ash value (- (* i 8))) #xff))
      (setq i (1+ i)))))

(defun nelisp-link--patch-le64 (vec pos value)
  "Write VALUE as 8-byte little-endian into VEC at POS."
  (let ((i 0))
    (while (< i 8)
      (aset vec (+ pos i) (logand (ash value (- (* i 8))) #xff))
      (setq i (1+ i)))))

(defun nelisp-link--check-rel32-range (d sym)
  "Signal `nelisp-link--rel32-overflow' if D is outside int32 range.
SYM is the relocation's referenced symbol (used only for error
reporting)."
  (unless (and (>= d (- (ash 1 31))) (< d (ash 1 31)))
    (signal 'nelisp-link--rel32-overflow (list sym d))))

(define-error 'nelisp-link--branch26-overflow
  "nelisp static linker: arm64 branch displacement out of range"
  'nelisp-link-error)

(defun nelisp-link--check-branch26-range (d sym)
  "Signal if byte displacement D cannot fit an AArch64 imm26 branch."
  (unless (and (zerop (logand d #x3))
               (>= (ash d -2) (- (ash 1 25)))
               (<  (ash d -2) (ash 1 25)))
    (signal 'nelisp-link--branch26-overflow (list sym d))))

(define-error 'nelisp-link--adrp-page-overflow
  "nelisp static linker: arm64 ADRP page displacement out of range"
  'nelisp-link-error)

(defun nelisp-link--check-adrp-page-range (d sym)
  "Signal if page displacement D cannot fit an AArch64 ADRP imm21."
  (unless (and (zerop (logand d #xFFF))
               (>= (ash d -12) (- (ash 1 20)))
               (<  (ash d -12) (ash 1 20)))
    (signal 'nelisp-link--adrp-page-overflow (list sym d))))

(defun nelisp-link--vec->ubstring (vec)
  "Convert byte VEC into a unibyte-string (= ELF writer input).
Uses small `unibyte-string' chunks because standalone NeLisp still
mis-handles large-arity `apply' calls on `unibyte-string'."
  (let ((n (length vec))
        (i 0)
        (chunks nil))
    (while (< i n)
      (let ((limit (if (< (+ i 32) n) (+ i 32) n))
            (bytes nil))
        (while (< i limit)
          (setq bytes (cons (aref vec i) bytes))
          (setq i (1+ i)))
        (push (apply #'unibyte-string (nreverse bytes)) chunks)))
    (apply #'concat (nreverse chunks))))

;; ---- §93.a (4) apply one + many ----

(defun nelisp-link-apply-reloc (bytes reloc symtab section-va)
  "Patch BYTES with one RELOC entry, return patched bytes.
BYTES is a unibyte-string or vector.  RELOC is a plist as built by
`nelisp-link-reloc'.  SYMTAB is a hash table from
`nelisp-link-symtab-make'.  SECTION-VA is the virtual base
address of the target section (= the start of BYTES in the loaded
image).  The return value matches the BYTES type (= string in →
string out, vector in → vector out)."
  (let* ((vec (nelisp-link--ensure-mutable bytes))
         (_patched (nelisp-link-apply-reloc-inplace vec reloc symtab section-va)))
    (if (stringp bytes)
        (nelisp-link--vec->ubstring vec)
      vec)))

(defun nelisp-link-apply-reloc-inplace (vec reloc symtab section-va)
  "Patch mutable byte vector VEC with one RELOC entry, then return VEC.
This is the destructive sibling of `nelisp-link-apply-reloc'.  Link passes that
already own the combined section use it to avoid copying that section once per
relocation."
  (let* ((offset (plist-get reloc :offset))
         (type (plist-get reloc :type))
         (sym-name (nelisp-link--reloc-symbol-name reloc))
         (addend (or (plist-get reloc :addend) 0))
         (entry (nelisp-link-symtab-lookup symtab sym-name))
         (S (or (and entry (plist-get entry :value))
                (signal 'nelisp-link--unresolved-symbol
                        (list sym-name)))))
    (pcase type
      ((or 'pc32 'plt32)
       (let* ((P (+ section-va offset 4))
              (d (- (+ S addend) P)))
         (nelisp-link--check-rel32-range d sym-name)
         (nelisp-link--patch-le32 vec offset d)))
      ('b26-pc
       (let* ((P (+ section-va offset))
              (d (- (+ S addend) P))
              (imm26 (logand (ash d -2) #x3ffffff))
              (cur (logior (aref vec offset)
                           (ash (aref vec (+ offset 1)) 8)
                           (ash (aref vec (+ offset 2)) 16)
                           (ash (aref vec (+ offset 3)) 24)))
              (patched (logior (logand cur #xfc000000) imm26)))
         (nelisp-link--check-branch26-range d sym-name)
         (nelisp-link--patch-le32 vec offset patched)))
      ('adr-prel-pg-hi21
       (let* ((P (+ section-va offset))
              (page-s (logand (+ S addend) (lognot #xFFF)))
              (page-p (logand P (lognot #xFFF)))
              (d (- page-s page-p))
              (imm21 (ash d -12))
              (immlo (logand imm21 #x3))
              (immhi (logand (ash imm21 -2) #x7ffff))
              (cur (logior (aref vec offset)
                           (ash (aref vec (+ offset 1)) 8)
                           (ash (aref vec (+ offset 2)) 16)
                           (ash (aref vec (+ offset 3)) 24)))
              (patched (logior (logand cur #x9F00001F)
                               (ash immlo 29)
                               (ash immhi 5))))
         (nelisp-link--check-adrp-page-range d sym-name)
         (nelisp-link--patch-le32 vec offset patched)))
      ('add-abs-lo12-nc
       (let* ((imm12 (logand (+ S addend) #xFFF))
              (cur (logior (aref vec offset)
                           (ash (aref vec (+ offset 1)) 8)
                           (ash (aref vec (+ offset 2)) 16)
                           (ash (aref vec (+ offset 3)) 24)))
              (patched (logior (logand cur #xFFC003FF)
                               (ash imm12 10))))
         (nelisp-link--patch-le32 vec offset patched)))
      ('abs64
       (nelisp-link--patch-le64 vec offset (+ S addend)))
      (_ (signal 'nelisp-link-error
                 (list :reloc-unsupported-type type))))
    vec))

(defun nelisp-link-apply-relocs (bytes relocs symtab section-va)
  "Patch BYTES with every entry in RELOCS, return patched bytes.
BYTES, SYMTAB, and SECTION-VA carry the same meaning as
`nelisp-link-apply-reloc'.  Each RELOC is applied in order against
the running buffer (= identical patch math to walking the list and
calling `nelisp-link-apply-reloc' once per entry).  Signals
`nelisp-link--unresolved-symbol' on the first missing referent."
  (let ((vec (nelisp-link--ensure-mutable bytes)))
    (dolist (r relocs)
      (setq vec (nelisp-link-apply-reloc vec r symtab section-va)))
    (if (stringp bytes)
        (nelisp-link--vec->ubstring vec)
      vec)))

;; ---- §93.a (5) test fixture ----

(defun nelisp-link--make-test-asm (bytes &optional relocs symbols)
  "Build a mock compiled-unit plist for §93.a unit testing.
BYTES is the section payload (= unibyte-string or vector).
RELOCS is a list of relocation plists; SYMBOLS is a list of
symbol-table entries.  The returned plist mirrors the
`(:type :sym :offset :addend)' entry shape that
`nelisp-asm-x86_64-emit-reloc' writes, so §93.b can switch the
helper out for live assembler output without breaking callers."
  (list :bytes (if (stringp bytes)
                   bytes
                 (nelisp-link--vec->ubstring bytes))
        :relocs (or relocs nil)
        :symbols (or symbols nil)))

;; ---- §93.b (1) compile-unit struct ----

(defun nelisp-link-unit-make (name sections symbols relocs)
  "Build a compile-unit plist for §93.b multi-unit linking.
NAME is a short string label (= e.g. \"main.o\").  SECTIONS is an
alist `((SECTION-NAME . BYTES) ...)' where SECTION-NAME is one of
`text' / `rodata' / `data' / `bss'; BYTES is a unibyte-string (or
vector) of section payload, except for `bss' where BYTES is an
integer = zero-fill byte size.  SYMBOLS is a list of
`nelisp-link-symbol' plists with `:value' interpreted as the
symbol's byte offset within its section in this unit (NOT a final
VA).  RELOCS is a list of `nelisp-link-reloc' plists with an
extra `:section' key naming the section in which the patch lives
(default `text').  Returns a plist consumable by
`nelisp-link-combine-sections' and `nelisp-link-units-2pass'."
  (list :name name :sections sections
        :symbols (or symbols nil) :relocs (or relocs nil)))

(defun nelisp-link--copy-aot-value (value)
  "Copy VALUE, including mutable strings and vectors.
Conses are copied by iterating along the cdr spine and recursing only
into the elements, so long lists (relocation lists of large units) do
not consume Lisp stack depth proportional to their length."
  (cond ((consp value)
         (let* ((head (cons (nelisp-link--copy-aot-value (car value)) nil))
                (tail head)
                (rest (cdr value)))
           (while (consp rest)
             (let ((cell (cons (nelisp-link--copy-aot-value (car rest)) nil)))
               (setcdr tail cell)
               (setq tail cell
                     rest (cdr rest))))
           (setcdr tail (nelisp-link--copy-aot-value rest))
           head))
        ((stringp value) (copy-sequence value))
        ((vectorp value) (vconcat (mapcar #'nelisp-link--copy-aot-value value)))
        (t value)))

;;;###autoload
(defun nelisp-link-unit-from-aot (name compiled)
  "Convert writer-format AOT COMPILED to a static link unit named NAME.
PC32 and PLT32 writer addends use the field origin; the linker uses
the end of that field, so add four exactly once at this boundary.
Locals are qualified by NAME for internal resolution.  This function
does not modify COMPILED; a converted unit must not be converted again."
  (unless (and (stringp name) (> (length name) 0)
               (listp compiled) (not (plist-member compiled :sections))
               (memq (plist-get compiled :machine) '(x86_64 aarch64))
               (plist-member compiled :text)
               (plist-member compiled :symbols)
               (plist-member compiled :relocs))
    (signal 'nelisp-link-error (list :invalid-aot-unit name)))
  (let* ((raw (nelisp-link--copy-aot-value compiled))
         (symbols (plist-get raw :symbols))
         (relocs (plist-get raw :relocs))
         (names (mapcar (lambda (s) (plist-get s :name)) symbols))
         (local-map nil))
    (dolist (sym symbols)
      (when (and (eq (plist-get sym :bind) 'local)
                 (not (eq (plist-get sym :section) 'undef)))
        (let* ((original (plist-get sym :name))
               (qualified (and (stringp original)
                               (format "__nelisp_local_%d_%s_%d_%s"
                                       (length name) name (length original) original))))
          (unless (and qualified (not (assoc original local-map))
                       (= 1 (cl-count original names :test #'equal))
                       (not (member qualified names))
                       (not (cl-find qualified relocs :test #'equal
                                     :key #'nelisp-link--reloc-symbol-name)))
            (signal 'nelisp-link-error (list :invalid-local-symbol original)))
          (push (cons original qualified) local-map))))
    (setq symbols (cl-remove-if (lambda (s) (eq (plist-get s :section) 'undef)) symbols))
    (dolist (sym symbols)
      (let ((qualified (cdr (assoc (plist-get sym :name) local-map))))
        (when (and qualified (eq (plist-get sym :bind) 'local))
          (plist-put sym :name qualified)
          (plist-put sym :bind 'global)
          (plist-put sym :aot-local t))))
    (setq relocs
          (mapcar
           (lambda (rel)
             (let* ((symbol (nelisp-link--reloc-symbol-name rel))
                    (qualified (cdr (assoc symbol local-map)))
                    (type (plist-get rel :type)))
               (when qualified
                 (when (plist-member rel :symbol) (plist-put rel :symbol qualified))
                 (when (plist-member rel :sym) (plist-put rel :sym qualified)))
               (when (memq type '(pc32 plt32))
                 (let ((addend (or (plist-get rel :addend) 0)))
                   (unless (integerp addend)
                     (signal 'nelisp-link-error (list :invalid-aot-addend addend)))
                   (setq rel (plist-put rel :addend (+ addend 4)))))
               rel))
           relocs))
    (nelisp-link-unit-make name
                           (list (cons 'text (plist-get raw :text))
                                 (cons 'rodata (plist-get raw :rodata))
                                 (cons 'data (plist-get raw :data))
                                 (cons 'bss (or (plist-get raw :bss-size) 0)))
                           symbols relocs)))

(defun nelisp-link--unit-section (unit section-name)
  "Return UNIT's SECTION-NAME bytes/size from its `:sections' alist,
or nil if the unit has no entry for that section."
  (cdr (assq section-name (plist-get unit :sections))))

(defun nelisp-link--section-length (sec section-name)
  "Return the contributed byte length of SEC under SECTION-NAME.
For `bss' SEC is an integer size; for the byte-bearing sections it
is a string/vector whose `length' is returned.  Returns 0 if SEC
is nil."
  (cond ((null sec) 0)
        ((eq section-name 'bss) sec)
        (t (length sec))))

;; ---- §93.b (2) section combine ----

(defun nelisp-link--bytes-append (acc bytes)
  "Return a fresh unibyte-string of ACC concatenated with BYTES.
ACC and BYTES are unibyte-strings or vectors; BYTES may be nil."
  (let* ((a (if (stringp acc) acc (nelisp-link--vec->ubstring acc)))
         (b (cond ((null bytes) "")
                  ((stringp bytes) bytes)
                  (t (nelisp-link--vec->ubstring bytes)))))
    (concat a b)))

(defconst nelisp-link-x86-text-alignment 64
  "Start alignment of every x86-64 text unit and of the linked text.
The generator (`nelisp-aot-compiler-hot-alignment') aligns hot entries
relative to the unit start (:entry 64) and pads unit ends to 64 (:unit-tail),
so the entries are absolutely 64-aligned only if every unit start is.")

(defun nelisp-link--unit-section-alignment (section-name machine)
  "Return the required start alignment for SECTION-NAME on MACHINE."
  (if (eq section-name 'text)
      (cond ((eq machine 'aarch64) 4)
            ((memq machine '(x86_64 62)) nelisp-link-x86-text-alignment)
            (t 1))
    1))

(defun nelisp-link--padding-bytes (n)
  "Return N zero bytes for inter-unit padding."
  (make-string n 0))

(defun nelisp-link-combine-sections (units &optional machine)
  "Concat all UNITS' same-named sections into one combined buffer.
For `text' / `rodata' / `data', the returned bytes are the
ordered concatenation of every unit's contribution (unit order =
UNITS order).  For `bss', the result is the integer sum of sizes.
Returns an alist `((SECTION-NAME . (:bytes BYTES :offsets ((UNIT-
NAME . OFFSET) ...))) ...)' covering text/rodata/data/bss.  The
`offsets' entry records each unit's starting position within the
combined section.  A unit that contributes 0 bytes still receives
an entry whose OFFSET equals the section's running length at the
time the unit was visited."
  (let ((result '())
        (sections '(text rodata data bss)))
    ;; The byte sections are collected as pieces and concatenated once:
    ;; appending each unit to a growing string copied the whole section
    ;; per unit (~60 s for a 40 MB reader of ~130 units).
    (dolist (sn sections)
      (let ((acc 0)                     ; running length (bss: total size)
            (pieces '())
            (offs '()))
        (dolist (u units)
          (let* ((uname (plist-get u :name))
                 (sec (nelisp-link--unit-section u sn))
                 (len (nelisp-link--section-length sec sn))
                 (align (nelisp-link--unit-section-alignment sn machine))
                 (off acc))
            (when (and (not (eq sn 'bss))
                       sec
                       (> align 1))
              (let ((aligned (nelisp-link--align-up off align)))
                (when (> aligned off)
                  ;; Units never fall through into each other.  Zero-fill
                  ;; preserves exact offsets on both target architectures.
                  (push (nelisp-link--padding-bytes (- aligned off)) pieces)
                  (setq off aligned))))
            (push (cons uname off) offs)
            (unless (eq sn 'bss)
              (push (cond ((null sec) "")
                          ((stringp sec) sec)
                          (t (nelisp-link--vec->ubstring sec)))
                    pieces))
            (setq acc (+ off len))))
        (push (cons sn (list :bytes (if (eq sn 'bss) acc
                                      (apply #'concat (nreverse pieces)))
                             :offsets (nreverse offs)))
              result)))
    (nreverse result)))

(defun nelisp-link--combined-offset (combined section-name unit-name)
  "Return the byte offset of UNIT-NAME within COMBINED SECTION-NAME.
Signals `nelisp-link-error' if the (section, unit) pair is absent
from COMBINED (= caller bug)."
  (let* ((entry (cdr (assq section-name combined)))
         (offs (and entry (plist-get entry :offsets)))
         (cell (and offs (assoc unit-name offs))))
    (unless cell
      (signal 'nelisp-link-error
              (list :missing-unit-offset section-name unit-name)))
    (cdr cell)))

;; ---- §93.b (3) 2-pass symtab merge with WEAK ----

(defun nelisp-link--symbol-section (sym)
  "Return the section-name for SYM (default `text')."
  (or (plist-get sym :section) 'text))

(defun nelisp-link--symbol-bind (sym)
  "Return SYM's binding keyword (= `global', `local', or `weak').
Defaults to `global' if the symbol omits `:bind'."
  (or (plist-get sym :bind) 'global))

(defun nelisp-link--sort-units-by-name (units)
  "Return UNITS sorted by `:name' (= deterministic WEAK tie-break)."
  (sort (copy-sequence units)
        (lambda (a b)
          (string< (plist-get a :name) (plist-get b :name)))))

(defun nelisp-link--compute-symbol-va (sym unit combined section-layout)
  "Compute the absolute VA of SYM defined in UNIT.
Combines the section base VA from SECTION-LAYOUT (= alist
`((SECTION-NAME . VA) ...)'), UNIT's offset within that section
(from COMBINED), and SYM's intra-unit `:value' offset."
  (let* ((sn (nelisp-link--symbol-section sym))
         (sec-va (or (cdr (assq sn section-layout))
                     (signal 'nelisp-link-error
                             (list :unknown-section sn))))
         (uoff (nelisp-link--combined-offset
                combined sn (plist-get unit :name)))
         (soff (plist-get sym :value)))
    (+ sec-va uoff soff)))

(defun nelisp-link--check-aot-local-collisions (units)
  "Reject references or definitions in other UNITS to AOT private names."
  (cl-loop for unit in units for index from 0 do
    (dolist (sym (plist-get unit :symbols))
      (when (plist-get sym :aot-local)
        (let ((name (plist-get sym :name)))
          (cl-loop for other in units for other-index from 0 do
            (unless (= index other-index)
              (when (or (equal (plist-get unit :name) (plist-get other :name))
                        (cl-find name (plist-get other :symbols) :test #'equal
                                 :key (lambda (s) (plist-get s :name)))
                        (cl-find name (plist-get other :relocs) :test #'equal
                                 :key #'nelisp-link--reloc-symbol-name))
                (signal 'nelisp-link-error
                        (list :aot-local-collision name (plist-get other :name)))))))))))

(defun nelisp-link--collect-defined-symbols (units combined section-layout)
  "Pass 1: build a global symtab for DEFINED symbols of UNITS.
For each unit's symbol, compute its absolute VA and insert into a
fresh hash table.  Duplicate handling:
  STRONG (= `global') + STRONG of same name  -> signals
  `nelisp-link--duplicate-symbol' (data: NAME, first unit, second
  unit);
  STRONG + WEAK (any order)                  -> STRONG wins;
  WEAK + WEAK                                -> first one wins,
  where \"first\" is determined by sorting UNITS by `:name' so the
  result is deterministic regardless of caller order.
Returns the populated symtab (= a hash table)."
  (nelisp-link--check-aot-local-collisions units)
  (let ((symtab (nelisp-link-symtab-make))
        (sorted (nelisp-link--sort-units-by-name units)))
    (dolist (unit sorted)
      (dolist (sym (plist-get unit :symbols))
        (let* ((bind (nelisp-link--symbol-bind sym))
               (name (plist-get sym :name))
               (existing (nelisp-link-symtab-lookup symtab name)))
          (when (memq bind '(global weak))
            (let* ((va (nelisp-link--compute-symbol-va
                        sym unit combined section-layout))
                   (entry (list :name name :value va
                                :size (or (plist-get sym :size) 0)
                                :section (nelisp-link--symbol-section sym)
                                :bind bind
                                :type (or (plist-get sym :type) 'func)
                                :unit (plist-get unit :name))))
              (cond
               ((null existing)
                (puthash name entry symtab))
               ((and (eq bind 'global)
                     (eq (plist-get existing :bind) 'global))
                (signal 'nelisp-link--duplicate-symbol
                        (list name
                              (plist-get existing :unit)
                              (plist-get unit :name))))
               ((and (eq bind 'global)
                     (eq (plist-get existing :bind) 'weak))
                (puthash name entry symtab))
               ;; WEAK incoming + STRONG existing  -> keep STRONG.
               ;; WEAK + WEAK                       -> keep existing
               ;; (= first by sorted UNITS order = deterministic).
               (t nil)))))))
    symtab))

(defun nelisp-link--reloc-section (rel)
  "Return the patch-target section name for RELoc, default `text'."
  (or (plist-get rel :section) 'text))

(defvar nelisp-link--unibyte-aset-ok 'unknown
  "Whether `aset' patches a unibyte string byte in place; `unknown' until probed.")

(defun nelisp-link--unibyte-aset-p ()
  "Return non-nil when a copied unibyte string can be patched with `aset'.
Probed once: writing bytes 0..255 must keep the string unibyte, keep its
length and read back the same bytes.  Otherwise relocation falls back to
byte vectors."
  (when (eq nelisp-link--unibyte-aset-ok 'unknown)
    (setq nelisp-link--unibyte-aset-ok
          (condition-case nil
              (let ((s (copy-sequence (unibyte-string 0 1 2 3)))
                    (ok t))
                (dolist (b '(255 128 127 0))
                  (aset s 1 b)
                  (unless (and (not (multibyte-string-p s))
                               (= (length s) 4) (= (string-bytes s) 4)
                               (= (aref s 1) b) (= (aref s 0) 0) (= (aref s 2) 2))
                    (setq ok nil)))
                ok)
            (error nil))))
  nelisp-link--unibyte-aset-ok)

(defun nelisp-link--resolve-relocs (units combined section-layout symtab)
  "Pass 2: patch every unit's relocs against the merged SYMTAB.
For each RELOC, the target byte position within its combined
section equals UNIT-OFFSET + RELOC-OFFSET.  Looks up the
referenced symbol; if missing, signals
`nelisp-link--unresolved-symbol' with `(SYM-NAME UNIT-NAME)'.
Returns a fresh alist `((SECTION-NAME . BYTES) ...)' covering
text/rodata/data + a `(bss . SIZE)' pass-through entry.  The
COMBINED argument is the output of `nelisp-link-combine-sections';
SECTION-LAYOUT is the same alist passed to pass 1."
  (let ((sections '(text rodata data))
        (out '()))
    (dolist (sn sections)
      (let* ((entry (cdr (assq sn combined)))
             (bytes (plist-get entry :bytes))
             (vec (if (and (stringp bytes) (not (multibyte-string-p bytes))
                           (nelisp-link--unibyte-aset-p))
                      ;; Patch a copy of the section string in place: the
                      ;; byte-vector round trip cost ~11 s per link.
                      (copy-sequence bytes)
                    (nelisp-link--ensure-mutable
                     (if (stringp bytes) bytes
                       (or bytes ""))))))
        (push (cons sn vec) out)))
    (let ((bss-entry (cdr (assq 'bss combined))))
      (push (cons 'bss (plist-get bss-entry :bytes)) out))
    (setq out (nreverse out))
    (dolist (unit units)
      (let ((uname (plist-get unit :name)))
        (dolist (rel (plist-get unit :relocs))
          (let* ((rsec (nelisp-link--reloc-section rel))
                 (uoff (nelisp-link--combined-offset
                        combined rsec uname))
                 (roff (plist-get rel :offset))
                 (sym-name (nelisp-link--reloc-symbol-name rel))
                 (entry (nelisp-link-symtab-lookup symtab sym-name)))
            (unless entry
              (signal 'nelisp-link--unresolved-symbol
                      (list sym-name uname)))
            (let* ((vec (cdr (assq rsec out)))
                   (sec-va (cdr (assq rsec section-layout)))
                   (combined-off (+ uoff roff))
                   (shifted (list :offset combined-off
                                  :type (plist-get rel :type)
                                  :symbol sym-name
                                  :addend (or (plist-get rel :addend)
                                              0))))
              (unless vec
                (signal 'nelisp-link-error
                        (list :reloc-bad-section rsec)))
              (setcdr (assq rsec out)
                      (nelisp-link-apply-reloc-inplace
                       vec shifted symtab sec-va)))))))
    ;; Convert vectors back to unibyte-strings for downstream consumers.
    (mapcar (lambda (cell)
              (let ((sn (car cell)) (v (cdr cell)))
                (cond
                 ((eq sn 'bss) cell)
                 ((stringp v) cell)
                 ((null v) (cons sn ""))
                 (t (cons sn (nelisp-link--vec->ubstring v))))))
            out)))

;; ---- §93.b (4) partial driver ----

(defun nelisp-link-units-2pass (units section-layout &optional machine)
  "Run §93.b pass 1 + pass 2 over UNITS and return the link result.
SECTION-LAYOUT is an alist `((SECTION-NAME . VIRTUAL-ADDRESS)
...)' that pins each combined section's load address; the caller
(= §93.c orchestrator) chooses these.  Returns a plist:
  `:bytes'           = alist of `((SECTION-NAME . BYTES) ...)' with
                       all relocs applied (= text/rodata/data +
                       `(bss . SIZE)' pass-through)
  `:symtab'          = the merged symbol table (= hash table)
  `:section-offsets' = the unit-offset map from
                       `nelisp-link-combine-sections' (verbatim)
Signals `nelisp-link--duplicate-symbol' on STRONG collisions and
`nelisp-link--unresolved-symbol' on missing externs."
  (let* ((combined (nelisp-link-combine-sections units machine))
         (symtab (nelisp-link--collect-defined-symbols
                  units combined section-layout))
         (bytes (nelisp-link--resolve-relocs
                 units combined section-layout symtab)))
    (list :bytes bytes :symtab symtab
          :section-offsets combined)))

;; ---- §93.c (1) layout compute ----

(defconst nelisp-link--default-base-va #x400000
  "Default ET_EXEC load base VA (= matches Doc 91 ELF writer).")

(defconst nelisp-link--default-page-size #x1000
  "Default page size used for RW segment alignment.")

(defconst nelisp-link--ehdr-size 64
  "Size of an ELF64 Ehdr in bytes (= Doc 91 fixed constant).")

(defconst nelisp-link--phdr-size 56
  "Size of an ELF64 Phdr in bytes (= Doc 91 fixed constant).")

(defun nelisp-link--align-up (n alignment)
  "Round N up to the next multiple of ALIGNMENT."
  (let ((rem (mod n alignment)))
    (if (zerop rem) n (+ n (- alignment rem)))))

(defun nelisp-link--section-len (combined section-name)
  "Return the byte length of SECTION-NAME in COMBINED.
COMBINED is the alist returned by `nelisp-link-combine-sections'.
For `bss', the stored payload is an integer size; for the byte-
bearing sections it is a string/vector whose `length' is returned.
Returns 0 if the section entry is absent."
  (let* ((entry (cdr (assq section-name combined)))
         (bytes (and entry (plist-get entry :bytes))))
    (cond ((null bytes) 0)
          ((eq section-name 'bss) bytes)
          (t (length bytes)))))

(defun nelisp-link--compute-layout (combined &optional base-va page-size text-alignment)
  "Compute section VA layout matching the Doc 91 ELF writer.
COMBINED is the alist returned by `nelisp-link-combine-sections'.
BASE-VA defaults to `nelisp-link--default-base-va' (= #x400000),
PAGE-SIZE defaults to `nelisp-link--default-page-size' (= 4 KB).
TEXT-ALIGNMENT defaults to 1; x86-64 callers pass
`nelisp-link-x86-text-alignment', matching the writer.
Returns an alist `((SECTION-NAME . VA) ...)' covering `text',
`rodata', `data', `bss'.  Placement strategy mirrors
`nelisp-elf--build-rich': Ehdr + Phdrs precede `.text', `.rodata'
follows `.text' in the same RX segment, `.data' starts on a fresh
page (= RW segment), `.bss' immediately follows `.data'.  PHNUM =
2 when either `.data' or `.bss' is non-empty (= matches the writer)."
  (let* ((bv (or base-va nelisp-link--default-base-va))
         (ps (or page-size nelisp-link--default-page-size))
         (text-size   (nelisp-link--section-len combined 'text))
         (rodata-size (nelisp-link--section-len combined 'rodata))
         (data-size   (nelisp-link--section-len combined 'data))
         (bss-size    (nelisp-link--section-len combined 'bss))
         (have-rw     (or (> data-size 0) (> bss-size 0)))
         (phnum       (if have-rw 2 1))
         (text-off    (nelisp-link--align-up
                       (+ nelisp-link--ehdr-size
                          (* nelisp-link--phdr-size phnum))
                       (or text-alignment 1)))
         (text-va     (+ bv text-off))
         (rodata-off  (+ text-off text-size))
         (rodata-va   (+ bv rodata-off))
         (rx-end      (+ rodata-off rodata-size))
         (data-off    (and have-rw (nelisp-link--align-up rx-end ps)))
         (data-va     (and have-rw (+ bv data-off)))
         (bss-va      (and have-rw (+ data-va data-size))))
    (list (cons 'text text-va)
          (cons 'rodata rodata-va)
          (cons 'data (or data-va (+ bv rx-end)))
          (cons 'bss (or bss-va (+ bv rx-end))))))

;; ---- §93.c (2) symtab export to ELF writer shape ----

(defun nelisp-link--export-symtab (symtab section-layout)
  "Convert SYMTAB hash table into ELF writer `:symbols' plist list.
SYMTAB is the merged symbol table produced by §93.b pass 1; each
entry has `:value' set to the symbol's absolute VA.  The Doc 91
ELF writer's rich path adds its own `section-vaddr' to the
supplied `:value' field, so this helper converts each VA back into
a section-relative byte offset using SECTION-LAYOUT (= alist
`((SECTION-NAME . VA) ...)').  Each output entry preserves
`:name', `:size', `:section', `:bind', `:type', and uses
section-offset for `:value'.  Symbols are returned in
deterministic order (= sorted by name)."
  (let (names)
    (maphash (lambda (k _v)
               (unless (nelisp-link-piece-symbol-p k) (push k names)))
             symtab)
    (setq names (sort names #'string<))
    (mapcar
     (lambda (name)
       (let* ((sym (gethash name symtab))
              (section (or (plist-get sym :section) 'text))
              (sec-va (or (cdr (assq section section-layout))
                          (signal 'nelisp-link-error
                                  (list :export-unknown-section
                                        section name))))
              (va (plist-get sym :value))
              (offset (- va sec-va)))
         (list :name name
               :value offset
               :size (or (plist-get sym :size) 0)
               :section section
               :bind (or (plist-get sym :bind) 'global)
               :type (or (plist-get sym :type) 'func))))
     names)))

;; ---- §93.c (3) top-level driver ----

(defun nelisp-link--bytes-or-empty (bytes-alist section-name)
  "Return the BYTES-ALIST entry for SECTION-NAME, or empty string."
  (let ((b (cdr (assq section-name bytes-alist))))
    (cond ((null b) "")
          ((stringp b) b)
          (t (nelisp-link--vec->ubstring b)))))

(defconst nelisp-link-hot-entry-symbols
  '("wf_bytecode_w_fast_run" "wf_bytecode_execute_frame" "wf_bytecode_w_function")
  "Hot entries whose absolute address is asserted 64-aligned when present.")

(defun nelisp-link--check-hot-alignment (units combined layout &optional symtab machine)
  "Signal `nelisp-link-error' unless hot entries land 64-aligned absolutely.
UNITS are the linked units (units without text are skipped); COMBINED
and LAYOUT are the combined sections and section VA layout of a link.
Every non-empty x86-64 text unit must start on a multiple of
`nelisp-link-x86-text-alignment' (the compiler aligns :entry 64 relative to its
unit start), and each of `nelisp-link-hot-entry-symbols' found in SYMTAB must
have an address that is 0 mod 64.  Other machines are not checked."
  (when (memq (or machine 'x86_64) '(x86_64 62))
    (let* ((n nelisp-link-x86-text-alignment)
           (text-va (cdr (assq 'text layout)))
           (offs (plist-get (cdr (assq 'text combined)) :offsets)))
      (unless (zerop (mod text-va n))
        (signal 'nelisp-link-error (list :text-start-misaligned text-va n)))
      (dolist (cell offs)
        (unless (or (zerop (mod (+ text-va (cdr cell)) n))
                    (let ((u (cl-find (car cell) units
                                      :key (lambda (x) (plist-get x :name))
                                      :test #'equal)))
                      (zerop (nelisp-link--section-length
                              (nelisp-link--unit-section u 'text) 'text))))
          (signal 'nelisp-link-error
                  (list :unit-start-misaligned (car cell)
                        (+ text-va (cdr cell)) n))))
      (when symtab
        (dolist (name nelisp-link-hot-entry-symbols)
          (let ((rec (nelisp-link-symtab-lookup symtab name)))
            (when (and rec (not (zerop (mod (plist-get rec :value) 64))))
              (signal 'nelisp-link-error
                      (list :hot-entry-misaligned name
                            (plist-get rec :value)))))))
      (nelisp-link--check-layout-residues units combined layout))))

(defun nelisp-link-units (file-path units
                                    &optional entry-sym section-layout
                                    machine entry-symbol-only)
  "Link UNITS and emit an executable ELF binary to FILE-PATH.
UNITS is a list of compile-unit plists (= `nelisp-link-unit-make').
ENTRY-SYM is the entry-point symbol name; defaults to `\"_start\"'.
SECTION-LAYOUT is an alist `((SECTION-NAME . VA) ...)'; when nil
it is computed by `nelisp-link--compute-layout' from the combined
sections so the linker's reloc patches match the ELF writer's
internal placement.  MACHINE is the arch tag forwarded to the ELF
writer (= `x86_64' / `aarch64' / integer); defaults to `x86_64'.
When ENTRY-SYMBOL-ONLY is non-nil, retain only the entry in the emitted
symbol table. All symbols still participate in relocation resolution.
Pipeline: combine sections (§93.b), compute layout (§93.c), run
2-pass symtab + reloc resolution (§93.b), export symtab to ELF
writer shape (§93.c), then call `nelisp-elf-write-binary' with
`:text' / `:rodata' / `:data' / `:bss-size' / `:symbols' /
  `:entry-sym' / `:machine'.  `:relocs' is intentionally omitted (=
relocs are fully resolved into the bytes already, so the writer
must NOT emit a `.rela.text' section).  Returns FILE-PATH."
  (require 'nelisp-elf-write)
  (let* ((mach (or machine 'x86_64))
         (text-alignment (if (memq mach '(x86_64 62))
                             nelisp-link-x86-text-alignment 1))
         (combined (nelisp-link-combine-sections units mach))
         (layout (or section-layout
                     (nelisp-link--compute-layout
                      combined nil (nelisp-elf-machine-page-size mach)
                      text-alignment)))
         (link-result (nelisp-link-units-2pass units layout mach))
         (bytes (plist-get link-result :bytes))
         (symtab (plist-get link-result :symtab))
         (_check (nelisp-link--check-hot-alignment units combined layout symtab mach))
         (symbols (nelisp-link--export-symtab symtab layout))
         (text (nelisp-link--bytes-or-empty bytes 'text))
         (rodata (nelisp-link--bytes-or-empty bytes 'rodata))
         (data (nelisp-link--bytes-or-empty bytes 'data))
         (bss-size (or (cdr (assq 'bss bytes)) 0))
         (entry (or entry-sym "_start"))
         (plist (list :text text
                      :text-alignment text-alignment
                      :rodata rodata
                      :data data
                      :bss-size bss-size
                      :symbols symbols
                      :entry-sym entry
                      :machine mach)))
    (unless (nelisp-link-symtab-lookup symtab entry)
      (signal 'nelisp-link--unresolved-symbol (list entry :entry)))
    (when entry-symbol-only
      (setq plist
            (plist-put plist :symbols
                       (cl-remove-if-not
                        (lambda (symbol) (equal (plist-get symbol :name) entry))
                        symbols))))
    (declare-function nelisp-elf-write-binary "nelisp-elf-write" (path s))
    (nelisp-elf-write-binary file-path plist)
    file-path))

(defconst nelisp-link--pe-image-base #x140000000
  "Default PE32+ image base (= matches `nelisp-pe-write').")

(defun nelisp-link--pe-section-rvas (combined imports)
  "Return PE section RVA metadata for COMBINED and IMPORTS."
  (require 'nelisp-pe-write)
  (let* ((text-size (nelisp-link--section-len combined 'text))
         (rodata-size (nelisp-link--section-len combined 'rodata))
         (data-size (+ (nelisp-link--section-len combined 'data)
                       (nelisp-link--section-len combined 'bss)))
         (text-rva nelisp-pe--section-alignment)
         (rodata-rva (and (> rodata-size 0)
                          (nelisp-pe--align-up (+ text-rva text-size)
                                               nelisp-pe--section-alignment)))
         (data-rva (and (> data-size 0)
                        (nelisp-pe--align-up
                         (+ (or rodata-rva text-rva)
                            (if (> rodata-size 0) rodata-size text-size))
                         nelisp-pe--section-alignment)))
         (idata-rva (and imports
                         (nelisp-pe--align-up
                          (+ (cond
                              ((> data-size 0) data-rva)
                              ((> rodata-size 0) rodata-rva)
                              (t text-rva))
                             (cond
                              ((> data-size 0) data-size)
                              ((> rodata-size 0) rodata-size)
                              (t text-size)))
                          nelisp-pe--section-alignment))))
    (list :text-rva text-rva
          :rodata-rva (or rodata-rva
                          (nelisp-pe--align-up (+ text-rva text-size)
                                               nelisp-pe--section-alignment))
          :data-rva (or data-rva
                        (nelisp-pe--align-up
                         (+ (or rodata-rva text-rva)
                            (if (> rodata-size 0) rodata-size text-size))
                         nelisp-pe--section-alignment))
          :idata-rva idata-rva)))

(defun nelisp-link--pe-layout (combined imports &optional image-base)
  "Return an absolute-VA section layout for PE linking."
  (let* ((base (or image-base nelisp-link--pe-image-base))
         (rvas (nelisp-link--pe-section-rvas combined imports))
         (data-va (+ base (plist-get rvas :data-rva))))
    (list (cons 'text (+ base (plist-get rvas :text-rva)))
          (cons 'rodata (+ base (plist-get rvas :rodata-rva)))
          (cons 'data data-va)
          (cons 'bss (+ data-va (nelisp-link--section-len combined 'data))))))

(defun nelisp-link--pe-import-names (imports)
  "Return IMPORTS' function names in import-table order."
  (let (names)
    (dolist (entry imports)
      (dolist (name (cdr entry))
        (push name names)))
    (nreverse names)))

(defun nelisp-link--pe-thunk-size (machine)
  "Per-import thunk size in bytes for MACHINE (`x86_64' / `aarch64')."
  ;; A thunk is a function entry too; preserve 16-byte x86 placement.
  (ignore machine)
  16)

(defun nelisp-link--pe-arm64-thunk-words (thunk-va iat-va)
  "Return the 4 instruction words of an ARM64 IAT thunk at THUNK-VA.
ADRP x16, IAT-page; ADD x16, x16, #IAT-lo12; LDR x16, [x16]; BR x16.
The ADD+LDR(0) split tolerates IAT slots that are only 4-aligned (the
PE idata builder packs the IAT after the name table without 8-byte
padding).  The static linker knows both absolute VAs, so the words are
fully resolved here (no relocs)."
  (let* ((page-delta (- (logand iat-va (lognot 4095))
                        (logand thunk-va (lognot 4095))))
         (page-imm (ash page-delta -12))
         (immlo (logand page-imm 3))
         (immhi (logand (ash page-imm -2) #x7ffff))
         (adrp (logior #x90000010 (ash immlo 29) (ash immhi 5)))
         (lo12 (logand iat-va 4095))
         (add (logior #x91000210 (ash lo12 10)))
         (ldr #xF9400210)
         (br #xD61F0200))
    (list adrp add ldr br)))

(defun nelisp-link--pe-import-thunk-unit (imports text-va text-offset
                                                  idata-info &optional machine)
  "Return a link-unit exporting import thunks for IMPORTS.
On x86_64 each thunk is `jmp qword ptr [rip+disp32]'; on aarch64 it is
`adrp x16 / ldr x16 / br x16'.  Thunks are named after the imported
function so direct call relocations can target them."
  (require 'nelisp-pe-write)
  (let ((cbuf (nelisp-pe--make-buffer))
        (symbols nil)
        (iat-map (plist-get idata-info :iat-rva-alist))
        (size (nelisp-link--pe-thunk-size machine))
        (cursor 0))
    (dolist (name (nelisp-link--pe-import-names imports))
      (let* ((iat-rva (or (cdr (assoc name iat-map))
                          (error "nelisp-link: missing IAT slot for %S" name)))
             (thunk-va (+ text-va text-offset cursor))
             (iat-va (+ nelisp-link--pe-image-base iat-rva)))
        (push (nelisp-link-symbol name cursor
                                  :section 'text :bind 'global :type 'func)
              symbols)
        (if (eq machine 'aarch64)
            (dolist (w (nelisp-link--pe-arm64-thunk-words thunk-va iat-va))
              (nelisp-pe--write-le32 cbuf w))
          (let ((disp (- iat-va (+ thunk-va 6))))
            (nelisp-pe--write-bytes cbuf (unibyte-string #xff #x25))
            (nelisp-pe--write-le32 cbuf disp)
            ;; The unconditional jump never executes the padding.
            (nelisp-pe--write-bytes
             cbuf (unibyte-string #x66 #x0f #x1f #x84 #x00
                                  #x00 #x00 #x00 #x00 #x90))))
        (setq cursor (+ cursor size))))
    (nelisp-link-unit-make "pe-import-thunks.o"
                           (list (cons 'text (nelisp-pe--buffer-bytes cbuf)))
                           (nreverse symbols)
                           nil)))

(defun nelisp-link--pe-empty-import-thunk-unit (imports &optional machine)
  "Return a size-only import thunk unit for PE layout prediction."
  (nelisp-link-unit-make
   "pe-import-thunks.o"
   (list (cons 'text (make-string (* (nelisp-link--pe-thunk-size machine)
                                     (length (nelisp-link--pe-import-names
                                              imports)))
                                  0)))
   nil nil))

(defun nelisp-link-units-pe32 (file-path units
                                         &optional entry-sym imports options)
  "Link UNITS and emit a PE32+ executable to FILE-PATH.
IMPORTS has the same shape as `nelisp-pe-write-exe-binary' generic :imports.
OPTIONS is a plist accepting PE image options such as :stack-reserve,
:subsystem (`console' or `gui'), :resources, :unwind and :aslr, which lets
Windows move the image and adds base relocations for that.
Imported function names are resolved by synthesized in-image thunks, so normal
Phase47 `extern-call' direct rel32 calls can target Windows IAT entries."
  (require 'nelisp-pe-write)
  (let* ((entry (or entry-sym "_start"))
         (machine (or (plist-get options :machine) 'x86_64))
         (normalized-imports (nelisp-pe--normalize-imports imports))
         (predict-units (if normalized-imports
                            (append units
                                    (list (nelisp-link--pe-empty-import-thunk-unit
                                           normalized-imports machine)))
                          units))
         (predict-combined (nelisp-link-combine-sections predict-units machine))
         (predict-rvas (nelisp-link--pe-section-rvas predict-combined
                                                     normalized-imports))
         (idata-info (and normalized-imports
                          (nelisp-pe--build-idata
                           (plist-get predict-rvas :idata-rva)
                           normalized-imports)))
         (orig-combined (nelisp-link-combine-sections units machine))
         (orig-text-size
          (nelisp-link--align-up
           (nelisp-link--section-len orig-combined 'text)
           (nelisp-link--unit-section-alignment 'text machine)))
         (predict-layout (nelisp-link--pe-layout predict-combined
                                                 normalized-imports))
         (text-va (cdr (assq 'text predict-layout)))
         (all-units (if normalized-imports
                        (append units
                                (list (nelisp-link--pe-import-thunk-unit
                                       normalized-imports text-va
                                       orig-text-size idata-info machine)))
                      units))
         (combined (nelisp-link-combine-sections all-units machine))
         (layout (nelisp-link--pe-layout combined normalized-imports))
         (link-result (nelisp-link-units-2pass all-units layout machine))
         (bytes (plist-get link-result :bytes))
         (symtab (plist-get link-result :symtab))
         (_check (nelisp-link--check-hot-alignment all-units combined layout symtab machine))
         (text (nelisp-link--bytes-or-empty bytes 'text))
         (rodata (nelisp-link--bytes-or-empty bytes 'rodata))
         (data (concat (nelisp-link--bytes-or-empty bytes 'data)
                       (make-string (or (cdr (assq 'bss bytes)) 0) 0)))
         (entry-symtab (nelisp-link-symtab-lookup symtab entry))
         (entry-rva (and entry-symtab
                         (- (plist-get entry-symtab :value)
                            nelisp-link--pe-image-base))))
    (unless entry-symtab
      (signal 'nelisp-link--unresolved-symbol (list entry :entry)))
    (nelisp-pe-write-exe-binary
     file-path
     (list :text text
           :rodata rodata
           :data data
           :entry-rva entry-rva
           :imports normalized-imports
           :machine (when (eq machine 'aarch64)
                      (progn (require 'nelisp-pe-write)
                             nelisp-pe--machine-arm64))
           :subsystem (plist-get options :subsystem)
           :resources (plist-get options :resources)
           :unwind (plist-get options :unwind)
           :aslr (plist-get options :aslr)
           :abs64-relocs (and (plist-get options :aslr)
                              (nelisp-link--pe-abs64-site-rvas
                               all-units combined layout nelisp-link--pe-image-base))
           :stack-reserve (plist-get options :stack-reserve)
           :stack-commit (plist-get options :stack-commit)
           :heap-reserve (plist-get options :heap-reserve)
           :heap-commit (plist-get options :heap-commit)))
    (when (eq machine 'x86_64)
      (require 'nelisp-native-pe-symbols)
      (nelisp-native-pe-symbols-append file-path symtab))
    file-path))

(defvar nelisp-pe-write-dll-image-base)
(declare-function nelisp-pe-write-dll-binary "nelisp-pe-write" (file-path spec))

(defun nelisp-link--pe-abs64-site-rvas (units combined layout image-base)
  "Return sorted RVAs of every `abs64' patch site in UNITS.
COMBINED and LAYOUT are the combined-section map and absolute section
layout used for linking; IMAGE-BASE is subtracted from section VAs."
  (let (rvas)
    (dolist (unit units)
      (let ((uname (plist-get unit :name)))
        (dolist (rel (plist-get unit :relocs))
          (when (eq (plist-get rel :type) 'abs64)
            (let* ((rsec (nelisp-link--reloc-section rel))
                   (uoff (nelisp-link--combined-offset combined rsec uname))
                   (sec-va (cdr (assq rsec layout))))
              (push (- (+ sec-va uoff (plist-get rel :offset)) image-base)
                    rvas))))))
    (sort (delete-dups rvas) #'<)))

(defun nelisp-link-units-pe32-dll (file-path units exports
                                             &optional imports options)
  "Link UNITS and emit a PE32+ DLL to FILE-PATH.
EXPORTS is a list of global symbol names, or (EXPORT-NAME . SYMBOL) pairs.
IMPORTS is as for `nelisp-link-units-pe32'.  OPTIONS is a plist:
  :image-base  preferred base (default #x180000000)
  :dll-name    export directory DLL name (default \"nelisp.dll\")
  :entry       DllMain symbol (default none: writer appends a TRUE stub)
  :no-reloc    omit .reloc (negative-control hook)
  :resources   resources for the .rsrc section
  :unwind      sorted (BEGIN END UNWIND-INFO) triples relative to linked .text
Every `abs64' relocation site in UNITS gets an IMAGE_REL_BASED_DIR64 entry.
Exported functions use the Win64 ABI (rcx, rdx, r8, r9 -> rax) as written by
the units; the linker does not translate calling conventions."
  (require 'nelisp-pe-write)
  (let* ((base (or (plist-get options :image-base) nelisp-pe-write-dll-image-base))
         (nelisp-link--pe-image-base base)
         (normalized-imports (nelisp-pe--normalize-imports imports))
         (predict-units (if normalized-imports
                            (append units
                                    (list (nelisp-link--pe-empty-import-thunk-unit
                                           normalized-imports 'x86_64)))
                          units))
         (predict-combined (nelisp-link-combine-sections predict-units 'x86_64))
         (predict-rvas (nelisp-link--pe-section-rvas predict-combined
                                                     normalized-imports))
         (idata-info (and normalized-imports
                          (nelisp-pe--build-idata
                           (plist-get predict-rvas :idata-rva)
                           normalized-imports)))
         (orig-combined (nelisp-link-combine-sections units 'x86_64))
         (orig-text-size
          (nelisp-link--align-up
           (nelisp-link--section-len orig-combined 'text)
           (nelisp-link--unit-section-alignment 'text 'x86_64)))
         (predict-layout (nelisp-link--pe-layout predict-combined
                                                 normalized-imports base))
         (all-units (if normalized-imports
                        (append units
                                (list (nelisp-link--pe-import-thunk-unit
                                       normalized-imports
                                       (cdr (assq 'text predict-layout))
                                       orig-text-size idata-info 'x86_64)))
                      units))
         (combined (nelisp-link-combine-sections all-units 'x86_64))
         (layout (nelisp-link--pe-layout combined normalized-imports base))
         (link-result (nelisp-link-units-2pass all-units layout 'x86_64))
         (bytes (plist-get link-result :bytes))
         (symtab (plist-get link-result :symtab))
         (data (concat (nelisp-link--bytes-or-empty bytes 'data)
                       (make-string (or (cdr (assq 'bss bytes)) 0) 0)))
         (resolve (lambda (sym what)
                    (let ((e (nelisp-link-symtab-lookup symtab sym)))
                      (unless e
                        (signal 'nelisp-link--unresolved-symbol (list sym what)))
                      (list :rva (- (plist-get e :value) base)))))
         (export-specs
          (mapcar (lambda (x)
                    (let ((name (if (consp x) (car x) x))
                          (sym (if (consp x) (cdr x) x)))
                      (cons name (funcall resolve sym :export))))
                  exports))
         (entry (plist-get options :entry)))
    (nelisp-pe-write-dll-binary
     file-path
     (list :text (nelisp-link--bytes-or-empty bytes 'text)
           :rodata (nelisp-link--bytes-or-empty bytes 'rodata)
           :data data
           :imports normalized-imports
           :exports export-specs
           :abs64-relocs (nelisp-link--pe-abs64-site-rvas
                          all-units combined layout base)
           :entry-rva (and entry (cadr (funcall resolve entry :entry)))
           :unwind (plist-get options :unwind)
           :dll-name (plist-get options :dll-name)
           :image-base base
           :resources (plist-get options :resources)
           :no-reloc (plist-get options :no-reloc)))
    file-path))

(defun nelisp-link--macho-exec-layout (combined &optional machine import-count)
  "Return absolute section layout for the arm64 Mach-O executable writer.
The writer's executable path has one __TEXT payload, so .rodata is linked
immediately after .text and appended to the emitted :text bytes.  .data and
.bss land in the writable __DATA segment that follows __TEXT.  Both sides
read the placement from `nelisp-mach-o-exe-layout', so a section can never
be relocated against an address the writer does not emit.  MACHINE selects
the page size and defaults to `aarch64'.  IMPORT-COUNT dyld imports add
`stubs', the address of the first stub, to the result."
  (require 'nelisp-mach-o-write)
  (let* ((text-size (nelisp-link--section-len combined 'text))
         (rodata-size (nelisp-link--section-len combined 'rodata))
         (layout (nelisp-mach-o-exe-layout
                  (+ text-size rodata-size)
                  (nelisp-link--section-len combined 'data)
                  (nelisp-link--section-len combined 'bss)
                  (or machine 'aarch64)
                  import-count))
         (text-va (plist-get layout :text-vmaddr)))
    (append
     (list (cons 'text text-va)
           (cons 'rodata (+ text-va text-size))
           (cons 'data (plist-get layout :data-sect-vmaddr))
           (cons 'bss (plist-get layout :bss-vmaddr)))
     (and (plist-get layout :stubs-vmaddr)
          (list (cons 'stubs (plist-get layout :stubs-vmaddr)))))))

(defun nelisp-link-units-macho-exec (file-path units
                                               &optional entry-sym machine
                                               options)
  "Link UNITS and emit an unsigned native macOS arm64 Mach-O executable.
This is the Mach-O sibling of `nelisp-link-units' / `nelisp-link-units-pe32'
for the standalone pure-Elisp pipeline.  The current executable writer supports
one __TEXT payload; therefore .text and .rodata are concatenated after all
relocations are resolved.  .data and .bss are emitted as the __data and __bss
sections of a writable __DATA segment.

OPTIONS is a plist.  :imports lists C names (\"write\") bound by dyld from
libSystem; each resolves to its stub, so a plain `bl' reaches it.
:platform, :minos and :sdk are passed to `nelisp-mach-o-write-executable'."
  (require 'nelisp-mach-o-write)
  (let* ((entry (or entry-sym "_main"))
         (mach (or machine 'aarch64))
         (combined (nelisp-link-combine-sections units mach))
         (bss-size (nelisp-link--section-len combined 'bss))
         (imports (plist-get options :imports))
         (layout (nelisp-link--macho-exec-layout combined mach
                                                 (length imports)))
         (symtab (nelisp-link--collect-defined-symbols units combined layout))
         (bytes (let ((va (cdr (assq 'stubs layout))))
                  (dolist (name imports)
                    (nelisp-link-symtab-add
                     symtab (nelisp-link-symbol name va))
                    (setq va (+ va 12)))
                  (nelisp-link--resolve-relocs units combined layout symtab)))
         (text (nelisp-link--bytes-or-empty bytes 'text))
         (rodata (nelisp-link--bytes-or-empty bytes 'rodata))
         (data (nelisp-link--bytes-or-empty bytes 'data))
         (entry-symtab (nelisp-link-symtab-lookup symtab entry)))
    (unless (eq mach 'aarch64)
      (signal 'nelisp-link-error (list :mach-o-exec-only-aarch64 mach)))
    (unless entry-symtab
      (signal 'nelisp-link--unresolved-symbol (list entry :entry)))
    (unless (zerop (- (plist-get entry-symtab :value)
                      (cdr (assq 'text layout))))
      (signal 'nelisp-link-error
              (list :mach-o-entry-must-start-text entry
                    (plist-get entry-symtab :value))))
    (nelisp-mach-o-write-executable
     file-path
     (list :text (concat text rodata)
           :data data
           :bss-size bss-size
           :machine mach
           :entry-sym entry
           :imports imports
           :platform (plist-get options :platform)
           :minos (plist-get options :minos)
           :sdk (plist-get options :sdk)))
    file-path))

;; ---- Phase 47.D P3: dynamically linked output ----

(defun nelisp-link-units-dynamic (file-path units imports &optional entry-sym interp)
  "Link UNITS into a *dynamically linked* ELF importing IMPORTS, to FILE-PATH.
IMPORTS is a list of (SONAME . SYMBOL): each is resolved by ld.so into a .got
slot, exposed to UNITS as a `__got_<SYMBOL>' symbol (an `abs64' reloc target)
whose value is the GOT slot VA.  A unit thus calls an imported function with
e.g. `movabs rax, __got_foo; mov rax,[rax]; call rax'.  ENTRY-SYM (default
\"_start\") names the entry point; its resolved VA becomes e_entry.  Links
.text/.rodata/.data/.bss and reuses `nelisp-elf-build-dynamic-binary' so the
GOT + section VAs pinned here match the emitted bytes.  Returns FILE-PATH
\(Phase 47.D P3)."
  (require 'nelisp-elf-write)
  (declare-function nelisp-elf--dynamic-layout "nelisp-elf-write"
                    (text-size imports &optional interp rodata-size data-size
                               bss-size))
  (declare-function nelisp-elf-build-dynamic-binary "nelisp-elf-write" (plist))
  (let* ((combined (nelisp-link-combine-sections units 'x86_64))
         (text-size (nelisp-link--section-len combined 'text))
         (rodata-size (nelisp-link--section-len combined 'rodata))
         (data-size (nelisp-link--section-len combined 'data))
         (bss-size (nelisp-link--section-len combined 'bss))
         (lay (nelisp-elf--dynamic-layout text-size imports interp
                                          rodata-size data-size bss-size))
         (got-alist (plist-get lay :got-va-map))
         ;; Pin every section + GOT slot at the SAME VAs the emitter will use,
         ;; so the 2-pass reloc resolution patches against the emitted layout.
         (layout (list (cons 'text   (plist-get lay :text-vaddr))
                       (cons 'rodata (plist-get lay :rodata-vaddr))
                       (cons 'data   (plist-get lay :data-vaddr))
                       (cons 'bss    (plist-get lay :bss-vaddr))))
         (symtab (nelisp-link--collect-defined-symbols units combined layout)))
    (nelisp-link--check-hot-alignment units combined layout symtab 'x86_64)
    (dolist (g got-alist)
      (nelisp-link-symtab-add
       symtab (nelisp-link-symbol (concat "__got_" (car g)) (cdr g))))
    ;; Step C: define the bare import name at its PLT stub VA, so an
    ;; `extern-call SYM' (a direct `call SYM') reaches the stub, which jumps
    ;; through the GOT slot ld.so fills.  Existing extern-call codegen thus
    ;; calls shared-library functions with no change.
    (dolist (p (plist-get lay :plt-va-map))
      (nelisp-link-symtab-add
       symtab (nelisp-link-symbol (car p) (cdr p))))
    (let* ((entry (or entry-sym "_start"))
           (entry-rec (nelisp-link-symtab-lookup symtab entry))
           (entry-vaddr (if entry-rec (plist-get entry-rec :value)
                          (signal 'nelisp-link--unresolved-symbol
                                  (list entry :entry))))
           (bytes (nelisp-link--resolve-relocs units combined layout symtab))
           (text (nelisp-link--bytes-or-empty bytes 'text))
           (rodata (nelisp-link--bytes-or-empty bytes 'rodata))
           (data (nelisp-link--bytes-or-empty bytes 'data))
           (elf (nelisp-elf-build-dynamic-binary
                 (list :text text :rodata rodata :data data :bss-size bss-size
                       :entry-vaddr entry-vaddr
                       :symbols (nelisp-link--export-symtab
                                 (let ((copy (copy-hash-table symtab)))
                                   (dolist (import imports)
                                     (remhash (cdr import) copy)
                                     (remhash (concat "__got_" (cdr import)) copy))
                                   copy) layout)
                       :imports imports :interp interp)))
           (coding-system-for-write 'binary))
      (with-temp-file file-path
        (set-buffer-multibyte nil)
        (insert elf))
      file-path)))

;; ---- layout: profile-ordered hot functions at pinned line residues ----
;;
;; GNU builds place `.text.hot' input sections first (the default ld script
;; lists `.text.unlikely .text.exit .text.startup .text.hot' before `.text',
;; and gcc -freorder-functions emits profile-hot functions there), so the hot
;; code of a release does not move when unrelated code changes size.  Here the
;; hot functions come from a committed profile list (generated by
;; tools/ai/layout/hot-order.py) and are linked first, right after the entry
;; unit.  Each is also pinned to a fixed address residue modulo
;; `nelisp-link-hot-modulus' (a multiple of 64 chosen by the generator), which
;; fixes the mapping of its code lines onto every front-end structure indexed
;; by the low address bits (Zen 3 op cache: 64 sets of 64-byte lines), whatever
;; the sizes of the functions before it.  Measured cause (target/layout/REPORT.txt):
;; equal-instruction rows moved 5-10% between builds through op-cache and L1
;; BTB conflicts among hot functions whose relative placement changed.
;;
;; A compiled x86-64 unit records where each defun starts (`:pieces') and the
;; assembler fixups that cross from one defun to another (`:xfixups'); with
;; them a unit can be split into one link unit per defun.  Cross-defun fixups
;; become pc32 relocations against `.Lpiece.' symbols, which are never
;; exported.

(defconst nelisp-link-hot-modulus 4096
  "Default period of the pinned residues of hot functions (bytes).")

(defvar nelisp-link-hot-layout (not (equal (getenv "NELISP_LINK_HOT") "0"))
  "Non-nil links the functions of the hot-order list first, at their residues.
NELISP_LINK_HOT=0 keeps the manifest order (the seed layout).")

(defconst nelisp-link--piece-prefix ".Lpiece."
  "Prefix of the internal symbols that tie split defuns together.")

(defun nelisp-link-piece-symbol-p (name)
  "Non-nil when NAME is an internal cross-piece symbol (never exported)."
  (string-prefix-p nelisp-link--piece-prefix name))

(defun nelisp-link--piece-index (starts pos)
  "Index of the piece in sorted vector STARTS that contains POS."
  (let ((lo 0) (hi (1- (length starts))))
    (while (< lo hi)
      (let ((mid (ash (+ lo hi 1) -1)))
        (if (<= (aref starts mid) pos) (setq lo mid) (setq hi (1- mid)))))
    lo))

(defun nelisp-link-x86-unit-pieces (labels fixups entry-names)
  "Return (:pieces P :xfixups X) for one x86-64 unit, or nil.
LABELS is the assembler's `(NAME . POS)' list (newest first, the first binding
wins as in `nelisp-asm-x86_64-resolve-fixups'), FIXUPS its `(SLOT . LABEL)' or
`(SLOT LABEL . ADDEND)' list, ENTRY-NAMES the defun names (strings) of the unit.
P lists `(NAME . START)' in address order; X lists `(SLOT TARGET ADDEND)' for
every fixup whose slot and target lie in different defuns.  Nil when the unit
has fewer than two defuns (nothing to split)."
  (let ((pos (make-hash-table :test 'equal)) (pieces nil))
    (dolist (cell labels)
      (let ((k (if (symbolp (car cell)) (symbol-name (car cell)) (car cell))))
        (unless (gethash k pos) (puthash k (cdr cell) pos))))
    (dolist (n entry-names)
      (let ((p (gethash n pos)))
        (when p (push (cons n p) pieces))))
    (setq pieces (sort pieces (lambda (a b) (< (cdr a) (cdr b)))))
    (when (cdr pieces)
      (let* ((starts (vconcat (cons 0 (cdr (mapcar #'cdr pieces)))))
             (lpos (make-hash-table :test 'eq)) (xf nil))
        (dolist (cell labels)
          (unless (gethash (car cell) lpos) (puthash (car cell) (cdr cell) lpos)))
        (dolist (fix fixups)
          (let* ((slot (car fix))
                 (label (if (consp (cdr fix)) (cadr fix) (cdr fix)))
                 (addend (if (consp (cdr fix)) (cddr fix) 0))
                 (target (gethash label lpos)))
            (when (and target
                       (/= (nelisp-link--piece-index starts slot)
                           (nelisp-link--piece-index starts target)))
              (push (list slot target addend) xf))))
        (list :pieces pieces
              :xfixups (sort xf (lambda (a b) (< (car a) (car b)))))))))

(defun nelisp-link--piece-symbol (unit-name pos)
  (format "%s%s@%x" nelisp-link--piece-prefix unit-name pos))

(defun nelisp-link-split-unit (unit)
  "Split UNIT into one link unit per defun using its `:pieces'/`:xfixups'.
Piece K is named UNIT-NAME#K and covers text [START_K, START_K+1); the first
piece also starts at 0 and keeps every non-text section, symbol and reloc.
Text symbols, text relocs and `:stackmap' records follow their offsets; every
cross-piece fixup becomes a pc32 reloc against a `.Lpiece.' symbol defined in
the target's piece.  The concatenation of the pieces in order, with no padding,
is byte-identical to UNIT's text after linking.  Returns a list of units, or
\(list UNIT) when UNIT carries no pieces."
  (let* ((pieces (plist-get unit :pieces))
         (sections (plist-get unit :sections))
         (text (cdr (assq 'text sections))))
    (if (or (null (cdr pieces)) (not (stringp text)))
        (list unit)
      (let* ((name (plist-get unit :name))
             (n (length pieces))
             (starts (vconcat (cons 0 (cdr (mapcar #'cdr pieces)))))
             (ends (vconcat (append (cdr (append starts nil)) (list (length text)))))
             (syms (make-vector n nil)) (rels (make-vector n nil))
             (smaps (make-vector n nil)) (extra nil) (extra-rels nil)
             (defs (make-hash-table :test 'equal))
             (byname (make-hash-table :test 'equal)))
        (dolist (s (plist-get unit :symbols))
          (if (eq (or (plist-get s :section) 'text) 'text)
              (let ((k (nelisp-link--piece-index starts (plist-get s :value))))
                (puthash (plist-get s :name) k byname)
                (push (plist-put (copy-sequence s) :value
                                 (- (plist-get s :value) (aref starts k)))
                      (aref syms k)))
            (push s extra)))
        (dolist (r (plist-get unit :relocs))
          (if (eq (or (plist-get r :section) 'text) 'text)
              (let ((k (nelisp-link--piece-index starts (plist-get r :offset))))
                (push (plist-put (copy-sequence r) :offset
                                 (- (plist-get r :offset) (aref starts k)))
                      (aref rels k)))
            (push r extra-rels)))
        (dolist (x (plist-get unit :xfixups))
          (let* ((slot (nth 0 x)) (target (nth 1 x))
                 (ks (nelisp-link--piece-index starts slot))
                 (kt (nelisp-link--piece-index starts target))
                 (sym (nelisp-link--piece-symbol name target)))
            (unless (gethash sym defs)
              (puthash sym t defs)
              (push (nelisp-link-symbol sym (- target (aref starts kt))
                                        :section 'text :bind 'global :type 'notype)
                    (aref syms kt)))
            (push (list :offset (- slot (aref starts ks)) :type 'pc32
                        :symbol sym :addend (nth 2 x) :section 'text)
                  (aref rels ks))))
        (dolist (f (plist-get unit :stackmap))
          (let ((k (gethash (plist-get f :name) byname)))
            (if k (push f (aref smaps k)) (push f (aref smaps 0)))))
        (let ((out nil))
          (dotimes (k n)
            (let ((u (list :name (format "%s#%d" name k)
                           :sections (cons (cons 'text (substring text (aref starts k)
                                                                  (aref ends k)))
                                           (and (= k 0)
                                                (cl-remove-if (lambda (c) (eq (car c) 'text))
                                                              sections)))
                           :symbols (append (nreverse (aref syms k))
                                            (and (= k 0) (nreverse extra)))
                           :relocs (append (sort (aref rels k)
                                                 (lambda (a b) (< (plist-get a :offset)
                                                                  (plist-get b :offset))))
                                           (and (= k 0) (nreverse extra-rels)))
                           :piece-of name
                           :piece-entry (car (nth k pieces)))))
              (when (or (aref smaps k) (plist-member unit :stackmap))
                (setq u (append u (list :stackmap (nreverse (aref smaps k))))))
              (push u out)))
          (nreverse out))))))

(defun nelisp-link-read-hot-order (file)
  "Read the hot-order list FILE: `(:modulus M :entries ((NAME . RESIDUE) ...))'.
Lines are `NAME RESIDUE'; `modulus M' sets the period; `#' starts a comment."
  (let ((period nelisp-link-hot-modulus) (entries nil))
    (when (and file (file-readable-p file))
      (with-temp-buffer
        (insert-file-contents file)
        (dolist (line (split-string (buffer-string) "\n" t))
          (let ((f (split-string line)))
            (cond ((or (null f) (string-prefix-p "#" (car f))))
                  ((string= (car f) "modulus") (setq period (string-to-number (cadr f))))
                  (t (push (cons (car f) (string-to-number (or (cadr f) "0"))) entries)))))))
    (dolist (e entries)
      (unless (and (zerop (mod (cdr e) 64)) (< -1 (cdr e) period))
        (signal 'nelisp-link-error (list :bad-hot-residue e period))))
    (list :modulus period :entries (nreverse entries))))

(defun nelisp-link--text-length (u)
  (let ((s (cdr (assq 'text (plist-get u :sections)))))
    (if (stringp s) (length s) 0)))

(defun nelisp-link--single-entry (unit want)
  "The listed function at offset 0 of UNIT when UNIT moves whole, else nil.
A unit without `:pieces' (one defun, or a hand-assembled unit) is placed as a
whole when the text symbol at its start is in WANT, the hot-order table."
  (and (not (plist-get unit :pieces))
       (> (nelisp-link--text-length unit) 0)
       (cl-some (lambda (s)
                  (and (eq (or (plist-get s :section) 'text) 'text)
                       (eql (plist-get s :value) 0)
                       (gethash (plist-get s :name) want)
                       (plist-get s :name)))
                (plist-get unit :symbols))))

(defun nelisp-link-layout-units (units order text-base &optional align)
  "Return UNITS with the functions of ORDER linked first, each at its residue.
ORDER is a `nelisp-link-read-hot-order' result, TEXT-BASE the absolute address
the linked text starts at, ALIGN the start alignment of every text unit (64).
The first unit (the entry unit) stays first.  Units that define a listed
function are split into per-defun pieces; the listed pieces follow in list
order (a unit without pieces whose first symbol is listed moves whole),
each preceded by an INT3 pad unit so that its address is congruent to
its residue modulo the list's modulus, and each tagged `:layout-residue' for
the link-time check.  Every other unit and piece keeps its original relative
order.  Without entries, or with `nelisp-link-hot-layout' nil, UNITS is
returned unchanged."
  (let* ((align (or align 64))
         (period (plist-get order :modulus))
         (entries (plist-get order :entries))
         (want (make-hash-table :test 'equal)))
    (dolist (e entries) (puthash (car e) (cdr e) want))
    (if (or (not nelisp-link-hot-layout) (null entries) (null units))
        units
      (let ((head (car units)) (hot (make-hash-table :test 'equal)) (rest nil))
        (dolist (u (cdr units))
          (if (and (plist-get u :pieces)
                   (cl-some (lambda (p) (gethash (car p) want)) (plist-get u :pieces)))
              (dolist (p (nelisp-link-split-unit u))
                (if (gethash (plist-get p :piece-entry) want)
                    (puthash (plist-get p :piece-entry) p hot)
                  (push p rest)))
            (let ((entry (nelisp-link--single-entry u want)))
              (if entry
                  (puthash entry u hot)
                (push u rest)))))
        (setq rest (nreverse rest))
        (let ((off (nelisp-link--align-up (nelisp-link--text-length head) align))
              (out (list head)) (npad 0))
          (dolist (e entries)
            (let ((p (gethash (car e) hot)))
              (when p
                (let* ((at (+ text-base off))
                       (pad (mod (- (cdr e) at) period)))
                  (when (> pad 0)
                    (push (nelisp-link-unit-make (format "hot-pad-%d.o" (cl-incf npad))
                                                 (list (cons 'text (fillarray (make-string pad 0) #xcc)))
                                                 nil nil)
                          out)
                    (setq off (+ off pad)))
                  (push (append p (list :layout-residue (cons (cdr e) period))) out)
                  (setq off (nelisp-link--align-up (+ off (nelisp-link--text-length p))
                                                   align))))))
          (append (nreverse out) rest))))))

(defun nelisp-link--check-layout-residues (units combined layout)
  "Signal `nelisp-link-error' unless every `:layout-residue' unit landed on it."
  (let ((text-va (cdr (assq 'text layout)))
        (offs (plist-get (cdr (assq 'text combined)) :offsets)))
    (dolist (u units)
      (let ((r (plist-get u :layout-residue)))
        (when r
          (let ((va (+ text-va (cdr (assoc (plist-get u :name) offs)))))
            (unless (= (mod va (cdr r)) (car r))
              (signal 'nelisp-link-error
                      (list :hot-residue-missed (plist-get u :name) va r)))))))))

(provide 'nelisp-static-linker)

;;; nelisp-static-linker.el ends here

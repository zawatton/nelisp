;;; nelisp-mach-o-write.el --- Mach-O 64-bit object writer  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Doc 100 §100.D Stage 2/3 — pure-elisp Mach-O ET_REL emitter for
;; macOS arm64 and x86_64 object files.  The public contract matches
;; the existing ELF writer's rich plist shape but emits a minimal
;; MH_OBJECT file:
;;
;;   Mach-O header (32 bytes)
;;   LC_SEGMENT_64 + embedded __text section_64
;;   LC_SYMTAB
;;   LC_DYSYMTAB       (locals, external definitions, undefined)
;;   LC_BUILD_VERSION  (without it ld64 guesses the platform)
;;   __text bytes
;;   nlist_64 symbol table
;;   string table
;;
;; Supported :machine values: `aarch64' and `x86_64'.

;;; Code:

(defconst nelisp-mach-o--mh-magic-64 #xFEEDFACF "MH_MAGIC_64.")
(defconst nelisp-mach-o--cpu-type-arm64  #x0100000C "CPU_TYPE_ARM64.")
(defconst nelisp-mach-o--cpu-type-x86-64 #x01000007 "CPU_TYPE_X86_64.")
(defconst nelisp-mach-o--cpu-subtype-arm64-all 0 "CPU_SUBTYPE_ARM64_ALL.")
(defconst nelisp-mach-o--cpu-subtype-x86-64-all 3 "CPU_SUBTYPE_X86_64_ALL.")
(defconst nelisp-mach-o--mh-object 1 "MH_OBJECT.")
(defconst nelisp-mach-o--lc-segment-64 #x19 "LC_SEGMENT_64.")
(defconst nelisp-mach-o--lc-symtab 2 "LC_SYMTAB.")
(defconst nelisp-mach-o--lc-dysymtab       #x0B "LC_DYSYMTAB.")
(defconst nelisp-mach-o--lc-build-version  #x32 "LC_BUILD_VERSION.")
(defconst nelisp-mach-o--vm-prot-rwx 7 "VM_PROT_READ | WRITE | EXECUTE.")
(defconst nelisp-mach-o--section-text-flags #x80000400
  "__text flags = S_REGULAR | S_ATTR_PURE_INSTRUCTIONS | S_ATTR_SOME_INSTRUCTIONS.")
(defconst nelisp-mach-o--n-ext #x01 "N_EXT.")
(defconst nelisp-mach-o--n-sect #x0E "N_SECT.")

;; x86_64 relocation type constants (for future reloc-aware emission).
(defconst nelisp-mach-o--x86-64-reloc-unsigned    0 "X86_64_RELOC_UNSIGNED.")
(defconst nelisp-mach-o--x86-64-reloc-signed       1 "X86_64_RELOC_SIGNED.")
(defconst nelisp-mach-o--x86-64-reloc-branch       2 "X86_64_RELOC_BRANCH.")
(defconst nelisp-mach-o--x86-64-reloc-got-load     4 "X86_64_RELOC_GOT_LOAD.")
(defconst nelisp-mach-o--x86-64-reloc-got          5 "X86_64_RELOC_GOT.")

;; arm64 relocation type constants (Doc: mach-o/arm64/reloc.h).
(defconst nelisp-mach-o--arm64-reloc-unsigned   0 "ARM64_RELOC_UNSIGNED.")
(defconst nelisp-mach-o--arm64-reloc-branch26   2 "ARM64_RELOC_BRANCH26.")
(defconst nelisp-mach-o--arm64-reloc-page21     3 "ARM64_RELOC_PAGE21.")
(defconst nelisp-mach-o--arm64-reloc-pageoff12  4 "ARM64_RELOC_PAGEOFF12.")
(defconst nelisp-mach-o--arm64-reloc-got-load-page21 5
  "ARM64_RELOC_GOT_LOAD_PAGE21.")
(defconst nelisp-mach-o--arm64-reloc-got-load-pageoff12 6
  "ARM64_RELOC_GOT_LOAD_PAGEOFF12.")
(defconst nelisp-mach-o--arm64-reloc-addend    10 "ARM64_RELOC_ADDEND.")

(defconst nelisp-mach-o--n-weak-def #x80 "N_WEAK_DEF, a bit of n_desc.")
(defconst nelisp-mach-o--object-minos "11.0"
  "Default minimum macOS version of an object: the first for arm64.")

(defconst nelisp-mach-o--relocation-info-size 8
  "sizeof(struct relocation_info).")

(defconst nelisp-mach-o--header-size 32 "sizeof(struct mach_header_64).")
(defconst nelisp-mach-o--segment-command-size 72 "sizeof(struct segment_command_64).")
(defconst nelisp-mach-o--section-size 80 "sizeof(struct section_64).")
(defconst nelisp-mach-o--symtab-command-size 24 "sizeof(struct symtab_command).")
(defconst nelisp-mach-o--nlist-64-size 16 "sizeof(struct nlist_64).")

(defun nelisp-mach-o--coerce-unibyte (str)
  "Return a unibyte copy of STR."
  (if (multibyte-string-p str)
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert str)
        (buffer-substring-no-properties (point-min) (point-max)))
    str))

(defun nelisp-mach-o--write-le32 (buf v)
  "Append unsigned 32-bit V to BUF in little-endian order."
  (with-current-buffer buf
    (insert (unibyte-string (logand v #xff)
                            (logand (ash v -8) #xff)
                            (logand (ash v -16) #xff)
                            (logand (ash v -24) #xff)))))

(defun nelisp-mach-o--write-le16 (buf v)
  "Append unsigned 16-bit V to BUF in little-endian order."
  (with-current-buffer buf
    (insert (unibyte-string (logand v #xff)
                            (logand (ash v -8) #xff)))))

(defun nelisp-mach-o--write-le64 (buf v)
  "Append unsigned 64-bit V to BUF in little-endian order."
  (let ((bytes (make-vector 8 0))
        (i 0))
    (while (< i 8)
      (aset bytes i (logand (ash v (- (* i 8))) #xff))
      (setq i (1+ i)))
    (with-current-buffer buf
      (insert (apply #'unibyte-string (append bytes nil))))))

(defun nelisp-mach-o--write-bytes (buf bytes)
  "Append raw BYTES to BUF."
  (with-current-buffer buf
    (insert (nelisp-mach-o--coerce-unibyte bytes))))

(defun nelisp-mach-o--write-pad (buf nbytes)
  "Append NBYTES zero bytes to BUF."
  (with-current-buffer buf
    (insert (make-string nbytes 0))))

(defun nelisp-mach-o--write-fixed-string (buf s width)
  "Append S to BUF, NUL-padded or truncated to WIDTH bytes."
  (let* ((bytes (encode-coding-string s 'utf-8 t))
         (trimmed (if (> (length bytes) width)
                      (substring bytes 0 width)
                    bytes)))
    (nelisp-mach-o--write-bytes buf trimmed)
    (nelisp-mach-o--write-pad buf (- width (length trimmed)))))

(defun nelisp-mach-o--align-up (n align)
  "Return N rounded up to ALIGN."
  (if (<= align 1)
      n
    (* (/ (+ n (1- align)) align) align)))

(defun nelisp-mach-o--normalize-symbol-name (name)
  "Return NAME with the macOS leading underscore prefix."
  (if (string-prefix-p "_" name)
      name
    (concat "_" name)))

(defun nelisp-mach-o--symbol-type (sym)
  "Return Mach-O n_type byte for SYM.
Section symbols (`text' / `rodata' / `data' / `bss') map to N_SECT
(plus N_EXT when global); `undef' symbols map to N_UNDF | N_EXT (an
import resolved at link time)."
  (let ((bind (or (plist-get sym :bind) 'local))
        (section (plist-get sym :section)))
    (cond
     ((eq section 'undef) nelisp-mach-o--n-ext)
     ((not (memq section '(text rodata data bss)))
      (signal 'error
              (list "nelisp-mach-o: unsupported symbol section" section)))
     ((memq bind '(global weak))
      (logior nelisp-mach-o--n-ext nelisp-mach-o--n-sect))
     ((eq bind 'local) nelisp-mach-o--n-sect)
     (t (signal 'error (list "nelisp-mach-o: unsupported symbol bind" bind))))))

(defun nelisp-mach-o--section-desc (descs key)
  "Return the section descriptor with KEY from DESCS, or nil."
  (let (found)
    (dolist (desc descs found)
      (when (and (null found) (eq (plist-get desc :key) key))
        (setq found desc)))))

(defun nelisp-mach-o--symbol-sect (sym descs)
  "Return the nlist_64 n_sect ordinal for SYM (0 = NO_SECT for undef).
DESCS is the ordered section-descriptor list of the emitted image."
  (let ((section (plist-get sym :section)))
    (if (eq section 'undef)
        0
      (let ((desc (nelisp-mach-o--section-desc descs section)))
        (unless desc
          (signal 'error
                  (list :mach-o-symbol-section-missing section
                        (plist-get sym :name))))
        (plist-get desc :ordinal)))))

(defun nelisp-mach-o--symbol-desc (sym)
  "Return the nlist_64 n_desc bits of SYM in an object file."
  (if (and (eq (plist-get sym :bind) 'weak)
           (not (eq (plist-get sym :section) 'undef)))
      nelisp-mach-o--n-weak-def
    0))

(defun nelisp-mach-o--symbol-group (sym)
  "Return the LC_DYSYMTAB group of SYM: 0 local, 1 external, 2 undefined."
  (cond ((eq (plist-get sym :section) 'undef) 2)
        ((memq (plist-get sym :bind) '(global weak)) 1)
        (t 0)))

(defun nelisp-mach-o--sort-symbols (symbols)
  "Return SYMBOLS in the order LC_DYSYMTAB requires.
Locals come first, then external definitions, then undefined symbols;
the order inside each group is kept."
  (let ((out nil))
    (dolist (group '(0 1 2))
      (dolist (sym symbols)
        (when (= group (nelisp-mach-o--symbol-group sym))
          (push sym out))))
    (nreverse out)))

(defun nelisp-mach-o--version (version)
  "Return VERSION in the packed xxxx.yy.zz form of the load commands.
VERSION is a string such as \"12.0\" or an integer that is already packed."
  (if (integerp version)
      version
    (let* ((parts (mapcar #'string-to-number (split-string version "\\.")))
           (major (nth 0 parts))
           (minor (or (nth 1 parts) 0))
           (patch (or (nth 2 parts) 0)))
      (unless (and (string-match-p
                    "\\`[0-9]+\\(\\.[0-9]+\\)\\{0,2\\}\\'" version)
                   (< major 65536) (< minor 256) (< patch 256))
        (signal 'error (list :mach-o-bad-version version)))
      (logior (ash major 16) (ash minor 8) patch))))

(defun nelisp-mach-o--apply-inline-addends (bytes relocs)
  "Return section BYTES with the addends of the `abs64' RELOCS stored.
ARM64_RELOC_UNSIGNED has no addend field: the linker adds the target to
the 64-bit value that is already in the section."
  (dolist (reloc relocs bytes)
    (let ((addend (or (plist-get reloc :addend) 0))
          (offset (or (plist-get reloc :offset) 0)))
      (when (and (eq (plist-get reloc :type) 'abs64) (/= addend 0))
        (setq bytes (concat (substring bytes 0 offset)
                            (with-temp-buffer
                              (set-buffer-multibyte nil)
                              (nelisp-mach-o--write-le64 (current-buffer) addend)
                              (buffer-string))
                            (substring bytes (+ offset 8))))))))

(defun nelisp-mach-o--reloc-spec (machine type)
  "Return (R_TYPE PCREL LENGTH) for a portable reloc TYPE on MACHINE.
TYPE uses the assembler/linker vocabulary (`b26-pc' / `abs64' /
`adr-prel-pg-hi21' / `add-abs-lo12-nc' / `adr-got-page' /
`ld64-got-lo12-nc').  Only aarch64 is supported —
x86_64 Mach-O relocs use inline addend conventions this writer does
not implement yet."
  (unless (eq machine 'aarch64)
    (signal 'error (list :mach-o-reloc-unsupported-machine machine type)))
  (pcase type
    ('b26-pc            (list nelisp-mach-o--arm64-reloc-branch26 1 2))
    ('adr-prel-pg-hi21  (list nelisp-mach-o--arm64-reloc-page21 1 2))
    ('add-abs-lo12-nc   (list nelisp-mach-o--arm64-reloc-pageoff12 0 2))
    ('adr-got-page      (list nelisp-mach-o--arm64-reloc-got-load-page21 1 2))
    ('ld64-got-lo12-nc
     (list nelisp-mach-o--arm64-reloc-got-load-pageoff12 0 2))
    ('abs64             (list nelisp-mach-o--arm64-reloc-unsigned 0 3))
    (_ (signal 'error (list :mach-o-reloc-unsupported-type type)))))

(defun nelisp-mach-o--write-relocation-info
    (buf r-address r-symbolnum pcrel length extern r-type)
  "Append one packed struct relocation_info to BUF."
  (nelisp-mach-o--write-le32 buf r-address)
  (nelisp-mach-o--write-le32
   buf
   (logior (logand r-symbolnum #xFFFFFF)
           (ash (logand pcrel 1) 24)
           (ash (logand length 3) 25)
           (ash (logand extern 1) 27)
           (ash (logand r-type #xF) 28))))

(defun nelisp-mach-o--write-relocs (buf relocs machine symbol-index)
  "Write RELOCS as relocation_info records into BUF.
SYMBOL-INDEX is an alist mapping mangled symbol names to their nlist
index.  A reloc with a non-zero addend is expanded to two records —
an ARM64_RELOC_ADDEND immediately followed by the target record, the
adjacency ld64 requires.  Returns the number of records written."
  (let ((n 0))
    (dolist (reloc relocs n)
      (let* ((type (plist-get reloc :type))
             (offset (or (plist-get reloc :offset) 0))
             (addend (or (plist-get reloc :addend) 0))
             (name (nelisp-mach-o--normalize-symbol-name
                    (or (plist-get reloc :symbol) (plist-get reloc :sym))))
             (index (or (cdr (assoc name symbol-index))
                        (signal 'error
                                (list :mach-o-reloc-unknown-symbol name))))
             (spec (nelisp-mach-o--reloc-spec machine type))
             (r-type (nth 0 spec))
             (pcrel (nth 1 spec))
             (length (nth 2 spec)))
        ;; UNSIGNED addends are in the section bytes, see
        ;; `nelisp-mach-o--apply-inline-addends'.
        (unless (or (zerop addend) (eq type 'abs64))
          (unless (memq type '(b26-pc adr-prel-pg-hi21 add-abs-lo12-nc))
            (signal 'error (list :mach-o-reloc-addend-not-allowed reloc)))
          ;; The addend field has 24 bits, signed.
          (unless (<= (- (ash 1 23)) addend (1- (ash 1 23)))
            (signal 'error (list :mach-o-reloc-addend-range reloc)))
          (nelisp-mach-o--write-relocation-info
           buf offset (logand addend #xFFFFFF) 0 2 0
           nelisp-mach-o--arm64-reloc-addend)
          (setq n (1+ n)))
        (nelisp-mach-o--write-relocation-info
         buf offset index pcrel length 1 r-type)
        (setq n (1+ n))))))

(defun nelisp-mach-o--validate-machine (machine)
  "Validate MACHINE and return a cons (CPUTYPE . CPUSUBTYPE)."
  (pcase machine
    ('aarch64 (cons nelisp-mach-o--cpu-type-arm64
                    nelisp-mach-o--cpu-subtype-arm64-all))
    ('x86_64  (cons nelisp-mach-o--cpu-type-x86-64
                    nelisp-mach-o--cpu-subtype-x86-64-all))
    (_ (signal 'error (list :mach-o-unsupported-machine machine)))))

(defun nelisp-mach-o--verify-entry-symbol (symbols entry-sym)
  "Verify ENTRY-SYM exists in SYMBOLS when non-nil."
  (when entry-sym
    (unless
        (catch 'found
          (dolist (sym symbols)
            (when (equal (plist-get sym :name) entry-sym)
              (throw 'found t))))
      (signal 'error (list "nelisp-mach-o: :entry-sym not found" entry-sym)))))

(defun nelisp-mach-o--count-reloc-records (relocs)
  "Return the number of relocation_info records RELOCS expands to.
A non-zero addend on a non-UNSIGNED reloc adds one ARM64_RELOC_ADDEND
record in front of its target record."
  (let ((n 0))
    (dolist (reloc relocs n)
      (setq n (1+ n))
      (when (and (not (eq (plist-get reloc :type) 'abs64))
                 (not (zerop (or (plist-get reloc :addend) 0))))
        (setq n (1+ n))))))

(defconst nelisp-mach-o--s-zerofill #x1 "S_ZEROFILL.")

(defun nelisp-mach-o--collect-section-descs (sections)
  "Return the ordered section-descriptor list for a SECTIONS plist.
Each descriptor is a plist with :key (`text' / `rodata' / `data' /
`bss'), :sectname, :segname, :bytes (nil for zerofill), :size, :addr
(assigned in a contiguous object address space), :flags, :align-log2,
:zerofill, and 1-based :ordinal.  Empty sections are omitted; __text
is always present."
  (let* ((text (or (plist-get sections :text)
                   (error "nelisp-mach-o: :text is required")))
         (rodata (plist-get sections :rodata))
         (data (plist-get sections :data))
         (bss-size (or (plist-get sections :bss-size) 0))
         (descs nil)
         (addr 0)
         (ordinal 0))
    (let ((add (lambda (key sectname segname bytes size flags
                            align-bytes align-log2 zerofill)
                 (setq addr (nelisp-mach-o--align-up addr align-bytes))
                 (setq ordinal (1+ ordinal))
                 (push (list :key key :sectname sectname :segname segname
                             :bytes bytes :size size :addr addr
                             :flags flags :align-log2 align-log2
                             :zerofill zerofill :ordinal ordinal)
                       descs)
                 (setq addr (+ addr size)))))
      (funcall add 'text "__text" "__TEXT" text (length text)
               nelisp-mach-o--section-text-flags 4 2 nil)
      (when (> (length (or rodata "")) 0)
        ;; __TEXT is never writable, so constants that hold pointers must
        ;; live in a data segment for dyld to relocate them.
        (funcall add 'rodata "__const"
                 (if (nelisp-mach-o--relocs-for-key
                      (plist-get sections :relocs) 'rodata)
                     "__DATA"
                   "__TEXT")
                 rodata (length rodata) 0 8 3 nil))
      (when (> (length (or data "")) 0)
        (funcall add 'data "__data" "__DATA" data (length data)
                 0 8 3 nil))
      (when (> bss-size 0)
        (funcall add 'bss "__bss" "__DATA" nil bss-size
                 nelisp-mach-o--s-zerofill 8 3 t)))
    (nreverse descs)))

(defun nelisp-mach-o--relocs-for-key (relocs key)
  "Return the RELOCS whose :section (default `text') equals KEY."
  (let (out)
    (dolist (reloc relocs (nreverse out))
      (when (eq (or (plist-get reloc :section) 'text) key)
        (push reloc out)))))

(defun nelisp-mach-o--build-bytes (sections)
  "Build a Mach-O MH_OBJECT byte image from SECTIONS.
Emits one LC_SEGMENT_64 whose section list covers __text plus any
non-empty __const / __data / __bss payloads, per-section relocation
tables, and the symtab/strtab pair."
  (let* ((symbols (nelisp-mach-o--sort-symbols
                   (or (plist-get sections :symbols)
                       (error "nelisp-mach-o: :symbols is required"))))
         (minos (nelisp-mach-o--version
                 (or (plist-get sections :minos)
                     nelisp-mach-o--object-minos)))
         (machine (or (plist-get sections :machine)
                      (error "nelisp-mach-o: :machine is required")))
         (relocs (plist-get sections :relocs))
         (cpu-pair (nelisp-mach-o--validate-machine machine))
         (cpu-type    (car cpu-pair))
         (cpu-subtype (cdr cpu-pair))
         (entry-sym (plist-get sections :entry-sym))
         (descs (nelisp-mach-o--collect-section-descs sections))
         (nsects (length descs))
         (ncmds 4)
         ;; 80 = LC_DYSYMTAB, 24 = LC_BUILD_VERSION without tools.
         (sizeofcmds (+ nelisp-mach-o--segment-command-size
                        (* nsects nelisp-mach-o--section-size)
                        nelisp-mach-o--symtab-command-size
                        80 24))
         (content-base (+ nelisp-mach-o--header-size sizeofcmds))
         ;; Reject relocs against sections absent from the image.
         (_ (dolist (reloc relocs)
              (let ((key (or (plist-get reloc :section) 'text)))
                (unless (and (memq key '(text rodata data))
                             (nelisp-mach-o--section-desc descs key))
                  (signal 'error
                          (list :mach-o-reloc-bad-section key reloc))))))
         ;; Address-space end over file-backed sections = file content end.
         (file-content-size
          (let ((end 0))
            (dolist (desc descs end)
              (unless (plist-get desc :zerofill)
                (setq end (max end (+ (plist-get desc :addr)
                                      (plist-get desc :size))))))))
         (vm-size
          (let ((end 0))
            (dolist (desc descs end)
              (setq end (max end (+ (plist-get desc :addr)
                                    (plist-get desc :size)))))))
         (reloc-base (nelisp-mach-o--align-up
                      (+ content-base file-content-size) 8))
         ;; Assign per-section reloff/nreloc, laid out contiguously.
         (reloc-plan
          (let ((cursor reloc-base)
                (plan nil))
            (dolist (desc descs (nreverse plan))
              (let* ((key (plist-get desc :key))
                     (group (nelisp-mach-o--relocs-for-key relocs key))
                     (n (nelisp-mach-o--count-reloc-records group)))
                (push (list :key key :group group :n n
                            :reloff (if group cursor 0))
                      plan)
                (setq cursor (+ cursor
                                (* n nelisp-mach-o--relocation-info-size)))))))
         (nreloc-total (apply #'+ (mapcar (lambda (p) (plist-get p :n))
                                          reloc-plan)))
         (symoff (+ reloc-base
                    (* nreloc-total nelisp-mach-o--relocation-info-size)))
         (nsyms (length symbols))
         (stroff (+ symoff (* nsyms nelisp-mach-o--nlist-64-size)))
         (strx-alist nil)
         (symbol-index nil)
         (sym-i 0)
         (strsize 1))
    (nelisp-mach-o--verify-entry-symbol symbols entry-sym)
    (dolist (sym symbols)
      (unless (memq (or (plist-get sym :type) 'notype)
                    '(func notype object))
        (signal 'error
                (list "nelisp-mach-o: unsupported symbol type"
                      (plist-get sym :type))))
      (let* ((name (or (plist-get sym :name)
                       (error "nelisp-mach-o: symbol missing :name")))
             (mangled (nelisp-mach-o--normalize-symbol-name name)))
        (push (cons mangled sym-i) symbol-index)
        (setq sym-i (1+ sym-i))
        (unless (assoc mangled strx-alist)
          (push (cons mangled strsize) strx-alist)
          (setq strsize (+ strsize (length (encode-coding-string mangled 'utf-8 t)) 1)))))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      ;; mach_header_64
      (nelisp-mach-o--write-le32 (current-buffer) nelisp-mach-o--mh-magic-64)
      (nelisp-mach-o--write-le32 (current-buffer) cpu-type)
      (nelisp-mach-o--write-le32 (current-buffer) cpu-subtype)
      (nelisp-mach-o--write-le32 (current-buffer) nelisp-mach-o--mh-object)
      (nelisp-mach-o--write-le32 (current-buffer) ncmds)
      (nelisp-mach-o--write-le32 (current-buffer) sizeofcmds)
      (nelisp-mach-o--write-le32 (current-buffer) 0)
      (nelisp-mach-o--write-le32 (current-buffer) 0)
      ;; LC_SEGMENT_64 + section_64[]
      (nelisp-mach-o--write-le32 (current-buffer) nelisp-mach-o--lc-segment-64)
      (nelisp-mach-o--write-le32
       (current-buffer)
       (+ nelisp-mach-o--segment-command-size
          (* nsects nelisp-mach-o--section-size)))
      (nelisp-mach-o--write-pad (current-buffer) 16)
      (nelisp-mach-o--write-le64 (current-buffer) 0)
      (nelisp-mach-o--write-le64 (current-buffer) vm-size)
      (nelisp-mach-o--write-le64 (current-buffer) content-base)
      (nelisp-mach-o--write-le64 (current-buffer) file-content-size)
      (nelisp-mach-o--write-le32 (current-buffer) nelisp-mach-o--vm-prot-rwx)
      (nelisp-mach-o--write-le32 (current-buffer) nelisp-mach-o--vm-prot-rwx)
      (nelisp-mach-o--write-le32 (current-buffer) nsects)
      (nelisp-mach-o--write-le32 (current-buffer) 0)
      (dolist (desc descs)
        (let* ((key (plist-get desc :key))
               (plan (let (found)
                       (dolist (p reloc-plan found)
                         (when (and (null found)
                                    (eq (plist-get p :key) key))
                           (setq found p))))))
          (nelisp-mach-o--write-fixed-string
           (current-buffer) (plist-get desc :sectname) 16)
          (nelisp-mach-o--write-fixed-string
           (current-buffer) (plist-get desc :segname) 16)
          (nelisp-mach-o--write-le64 (current-buffer) (plist-get desc :addr))
          (nelisp-mach-o--write-le64 (current-buffer) (plist-get desc :size))
          (nelisp-mach-o--write-le32
           (current-buffer)
           (if (plist-get desc :zerofill)
               0
             (+ content-base (plist-get desc :addr))))
          (nelisp-mach-o--write-le32 (current-buffer)
                                     (plist-get desc :align-log2))
          (nelisp-mach-o--write-le32 (current-buffer) (plist-get plan :reloff))
          (nelisp-mach-o--write-le32 (current-buffer) (plist-get plan :n))
          (nelisp-mach-o--write-le32 (current-buffer) (plist-get desc :flags))
          (nelisp-mach-o--write-le32 (current-buffer) 0)
          (nelisp-mach-o--write-le32 (current-buffer) 0)
          (nelisp-mach-o--write-le32 (current-buffer) 0)))
      ;; LC_SYMTAB
      (nelisp-mach-o--write-le32 (current-buffer) nelisp-mach-o--lc-symtab)
      (nelisp-mach-o--write-le32 (current-buffer) nelisp-mach-o--symtab-command-size)
      (nelisp-mach-o--write-le32 (current-buffer) symoff)
      (nelisp-mach-o--write-le32 (current-buffer) nsyms)
      (nelisp-mach-o--write-le32 (current-buffer) stroff)
      (nelisp-mach-o--write-le32 (current-buffer) strsize)
      ;; LC_DYSYMTAB: first index and count of each group, the rest unused
      (nelisp-mach-o--write-le32 (current-buffer) nelisp-mach-o--lc-dysymtab)
      (nelisp-mach-o--write-le32 (current-buffer) 80)
      (let ((first 0))
        (dolist (group '(0 1 2))
          (let ((count 0))
            (dolist (sym symbols)
              (when (= group (nelisp-mach-o--symbol-group sym))
                (setq count (1+ count))))
            (nelisp-mach-o--write-le32 (current-buffer) first)
            (nelisp-mach-o--write-le32 (current-buffer) count)
            (setq first (+ first count)))))
      (nelisp-mach-o--write-pad (current-buffer) 48)
      ;; LC_BUILD_VERSION (platform macOS, no tools)
      (nelisp-mach-o--write-le32 (current-buffer)
                                 nelisp-mach-o--lc-build-version)
      (nelisp-mach-o--write-le32 (current-buffer) 24)
      (nelisp-mach-o--write-le32 (current-buffer) 1)
      (nelisp-mach-o--write-le32 (current-buffer) minos)
      (nelisp-mach-o--write-le32 (current-buffer) minos)
      (nelisp-mach-o--write-le32 (current-buffer) 0)
      ;; section payloads (file image mirrors the address layout)
      (dolist (desc descs)
        (unless (plist-get desc :zerofill)
          (let ((pad (- (+ content-base (plist-get desc :addr))
                        (buffer-size))))
            (when (> pad 0)
              (nelisp-mach-o--write-pad (current-buffer) pad)))
          (nelisp-mach-o--write-bytes
           (current-buffer)
           (nelisp-mach-o--apply-inline-addends
            (plist-get desc :bytes)
            (nelisp-mach-o--relocs-for-key relocs (plist-get desc :key))))))
      ;; relocation_info[] per section (ADDEND records adjacent)
      (let ((pad (- reloc-base (buffer-size))))
        (when (> pad 0)
          (nelisp-mach-o--write-pad (current-buffer) pad)))
      (dolist (plan reloc-plan)
        (let ((group (plist-get plan :group)))
          (when group
            (let ((written (nelisp-mach-o--write-relocs
                            (current-buffer) group machine symbol-index)))
              (unless (= written (plist-get plan :n))
                (signal 'error
                        (list :mach-o-reloc-count-drift
                              (plist-get plan :key)
                              written (plist-get plan :n))))))))
      ;; nlist_64[] — n_value is the object-space address (section addr
      ;; + section-relative :value), n_sect the 1-based ordinal.
      (dolist (sym symbols)
        (let* ((name (plist-get sym :name))
               (mangled (nelisp-mach-o--normalize-symbol-name name))
               (strx (cdr (assoc mangled strx-alist)))
               (section (plist-get sym :section))
               (desc (and (not (eq section 'undef))
                          (nelisp-mach-o--section-desc descs section)))
               (value (if desc
                          (+ (plist-get desc :addr)
                             (or (plist-get sym :value) 0))
                        (or (plist-get sym :value) 0))))
          (nelisp-mach-o--write-le32 (current-buffer) strx)
          (insert (unibyte-string (nelisp-mach-o--symbol-type sym)))
          (insert (unibyte-string (nelisp-mach-o--symbol-sect sym descs)))
          (nelisp-mach-o--write-le16 (current-buffer)
                                     (nelisp-mach-o--symbol-desc sym))
          (nelisp-mach-o--write-le64 (current-buffer) value)))
      ;; string table
      (insert (unibyte-string 0))
      (dolist (entry (nreverse strx-alist))
        (nelisp-mach-o--write-bytes (current-buffer) (car entry))
        (insert (unibyte-string 0)))
      (buffer-substring-no-properties (point-min) (point-max)))))

;;; ---- Doc 100 §100.E MH_EXECUTE — native macOS executable ----
;;
;; A hand-built no-dyld LC_UNIXTHREAD image is REJECTED by the macOS 26
;; kernel ("permission denied"); a runnable executable MUST load
;; /usr/lib/dyld and link libSystem — even though all real work is done
;; through raw `svc' syscalls.  Apple Silicon also mandates a code
;; signature, so the unsigned image emitted here is signed afterwards
;; (system `codesign -s -' for now; pure-elisp ad-hoc signing follows).
;; The exact layout replicated below is documented, byte-for-byte, in
;; tools/macos-probe/e1-blueprint.txt (e1 = a known-good `clang' build).

(defconst nelisp-mach-o--mh-execute 2 "MH_EXECUTE.")
(defconst nelisp-mach-o--exe-flags #x200085
  "MH_NOUNDEFS | MH_DYLDLINK | MH_TWOLEVEL | MH_PIE.")
(defconst nelisp-mach-o--lc-dyld-chained-fixups #x80000034 "LC_DYLD_CHAINED_FIXUPS.")
(defconst nelisp-mach-o--lc-dyld-exports-trie    #x80000033 "LC_DYLD_EXPORTS_TRIE.")
(defconst nelisp-mach-o--lc-load-dylinker  #x0E "LC_LOAD_DYLINKER.")
(defconst nelisp-mach-o--lc-uuid           #x1B "LC_UUID.")
(defconst nelisp-mach-o--lc-source-version #x2A "LC_SOURCE_VERSION.")
(defconst nelisp-mach-o--lc-main           #x80000028 "LC_MAIN.")
(defconst nelisp-mach-o--lc-load-dylib     #x0C "LC_LOAD_DYLIB.")
(defconst nelisp-mach-o--lc-function-starts #x26 "LC_FUNCTION_STARTS.")
(defconst nelisp-mach-o--lc-data-in-code   #x29 "LC_DATA_IN_CODE.")
(defconst nelisp-mach-o--vm-prot-rx 5 "VM_PROT_READ | VM_PROT_EXECUTE.")
(defconst nelisp-mach-o--vm-prot-rw 3 "VM_PROT_READ | VM_PROT_WRITE.")
(defconst nelisp-mach-o--vm-prot-r  1 "VM_PROT_READ.")
(defconst nelisp-mach-o--exe-page-size-arm64  #x4000 "arm64 macOS page = 16 KiB.")
(defconst nelisp-mach-o--exe-page-size-x86-64 #x1000 "x86_64 macOS page = 4 KiB.")
(defconst nelisp-mach-o--exe-text-vmaddr #x100000000 "__TEXT vmaddr (top of __PAGEZERO).")
(defconst nelisp-mach-o--exe-code-off 728
  "File offset of __text in the MH_EXECUTE image.
Matches ld/clang; leaves >=16 bytes of slack after the load commands so
`codesign' can insert LC_CODE_SIGNATURE, and keeps the exports-trie /
symtab addresses identical to the e1 blueprint for milestone 1.")
(defconst nelisp-mach-o--exe-minos #x1A0000 "minos 26.0.0.")
(defconst nelisp-mach-o--exe-sdk   #x1A0200 "sdk 26.2.0.")
(defconst nelisp-mach-o--exe-ro-ncmds 15
  "Load command count of the fixed MH_EXECUTE command set.
Counts every command except the optional writable __DATA segment.")
(defconst nelisp-mach-o--exe-ro-sizeofcmds 648
  "Byte size of the fixed MH_EXECUTE command set.
Excludes the optional __DATA LC_SEGMENT_64 and its section headers.")

(defconst nelisp-mach-o--exe-platforms
  '((macos 1 nil nil)
    (ios 2 "16.0" "18.0")
    (ios-simulator 7 "16.0" "18.0"))
  "Executable platforms as (NAME PLATFORM-NUMBER MINOS SDK).
The numbers are PLATFORM_MACOS, PLATFORM_IOS and PLATFORM_IOSSIMULATOR
of <mach-o/loader.h>.  A nil version selects `nelisp-mach-o--exe-minos'
or `nelisp-mach-o--exe-sdk'.")

(defconst nelisp-mach-o--exe-stub-size 12 "Bytes of one __stubs entry.")

;; Section types (<mach-o/loader.h>).
(defconst nelisp-mach-o--s-non-lazy-symbol-pointers #x6)
(defconst nelisp-mach-o--s-symbol-stubs #x8)
;; <mach-o/fixup-chains.h>.
(defconst nelisp-mach-o--chained-import 1 "DYLD_CHAINED_IMPORT.")
(defconst nelisp-mach-o--chained-ptr-64-offset 6 "DYLD_CHAINED_PTR_64_OFFSET.")

(defun nelisp-mach-o--exe-platform (name minos sdk)
  "Return (NUMBER MINOS SDK) words for platform NAME.
MINOS and SDK are optional version strings overriding the platform's
defaults."
  (let ((entry (or (assq (or name 'macos) nelisp-mach-o--exe-platforms)
                   (signal 'error (list "nelisp-mach-o: unsupported platform"
                                        name)))))
    (let ((min (or minos (nth 2 entry)))
          (sdk-v (or sdk (nth 3 entry))))
      (list (nth 1 entry)
            (if min (nelisp-mach-o--version min) nelisp-mach-o--exe-minos)
            (if sdk-v (nelisp-mach-o--version sdk-v) nelisp-mach-o--exe-sdk)))))

(defun nelisp-mach-o--exe-import-fixups (imports segment-count data-segment
                                                 data-offset page)
  "Return the LC_DYLD_CHAINED_FIXUPS payload binding IMPORTS.
IMPORTS are C names resolved in the first dylib.  Their pointers are the
first words of segment number DATA-SEGMENT (of SEGMENT-COUNT), whose
offset from the Mach-O header is DATA-OFFSET; PAGE is the page size."
  (let* ((n (length imports))
         (starts-off 32)
         ;; dyld_chained_starts_in_image, padded to 8 bytes.
         (image-size (nelisp-mach-o--align-up (+ 4 (* segment-count 4)) 8))
         (segment-size 24)           ; one page_start entry
         (imports-off (+ starts-off image-size segment-size))
         (symbols-off (+ imports-off (* n 4)))
         (pool (list (string 0)))
         (pool-size 1)
         (offsets nil))
    (dolist (name imports)
      (let ((s (concat "_" name (string 0))))
        (push pool-size offsets)
        (push s pool)
        (setq pool-size (+ pool-size (length s)))))
    (setq offsets (nreverse offsets))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((b (current-buffer)))
        ;; dyld_chained_fixups_header
        (nelisp-mach-o--write-le32 b 0)             ; fixups_version
        (nelisp-mach-o--write-le32 b starts-off)
        (nelisp-mach-o--write-le32 b imports-off)
        (nelisp-mach-o--write-le32 b symbols-off)
        (nelisp-mach-o--write-le32 b n)             ; imports_count
        (nelisp-mach-o--write-le32 b nelisp-mach-o--chained-import)
        (nelisp-mach-o--write-le32 b 0)             ; symbols_format
        (nelisp-mach-o--write-le32 b 0)             ; pad to 32
        ;; dyld_chained_starts_in_image
        (nelisp-mach-o--write-le32 b segment-count)
        (dotimes (i segment-count)
          (nelisp-mach-o--write-le32 b (if (= i data-segment) image-size 0)))
        (nelisp-mach-o--write-pad b (- (+ starts-off image-size)
                                       (buffer-size)))
        ;; dyld_chained_starts_in_segment
        (nelisp-mach-o--write-le32 b segment-size)
        (nelisp-mach-o--write-le16 b page)
        (nelisp-mach-o--write-le16 b nelisp-mach-o--chained-ptr-64-offset)
        (nelisp-mach-o--write-le64 b data-offset)
        (nelisp-mach-o--write-le32 b 0)             ; max_valid_pointer
        (nelisp-mach-o--write-le16 b 1)             ; page_count
        (nelisp-mach-o--write-le16 b 0)             ; page_start[0]
        ;; dyld_chained_import[]: lib_ordinal:8 weak:1 name_offset:23
        (dolist (off offsets)
          (nelisp-mach-o--write-le32 b (logior 1 (ash off 9))))
        (dolist (s (nreverse pool))
          (nelisp-mach-o--write-bytes b s))
        (nelisp-mach-o--write-pad
         b (- (nelisp-mach-o--align-up (buffer-size) 8) (buffer-size)))
        (buffer-substring-no-properties (point-min) (point-max))))))

(defun nelisp-mach-o--exe-got (count)
  "Return COUNT GOT words holding chained bind pointers.
Each is a dyld_chained_ptr_64_bind: ordinal in bits 0-23, `next' (in
4-byte strides) in bits 51-62, bind in bit 63.  The chain ends at the
last word."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (dotimes (i count)
      (nelisp-mach-o--write-le32 (current-buffer) i)
      (nelisp-mach-o--write-le32
       (current-buffer)
       (logior #x80000000 (ash (if (< i (1- count)) 2 0) 19))))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun nelisp-mach-o--exe-stubs (count stubs-vmaddr got-vmaddr)
  "Return COUNT arm64 stubs at STUBS-VMADDR branching through GOT-VMADDR.
Each stub is `adrp x16, slot@PAGE; ldr x16, [x16, slot@PAGEOFF]; br x16'."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (dotimes (i count)
      (let* ((pc (+ stubs-vmaddr (* i nelisp-mach-o--exe-stub-size)))
             (slot (+ got-vmaddr (* i 8)))
             (imm21 (logand (- (ash slot -12) (ash pc -12)) #x1fffff)))
        (nelisp-mach-o--write-le32
         (current-buffer)
         (logior #x90000010
                 (ash (logand imm21 3) 29)
                 (ash (ash imm21 -2) 5)))
        (nelisp-mach-o--write-le32
         (current-buffer)
         (logior #xF9400210 (ash (ash (logand slot #xfff) -3) 10)))
        (nelisp-mach-o--write-le32 (current-buffer) #xD61F0200)))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun nelisp-mach-o--exe-page-size (machine)
  "Return executable page size for MACHINE."
  (if (eq machine 'x86_64)
      nelisp-mach-o--exe-page-size-x86-64
    nelisp-mach-o--exe-page-size-arm64))

;; LC_DYLD_CHAINED_FIXUPS payload for an image with no dynamic binding.
;; It is header + starts_in_image with zero seg_info_offset entries.
(defun nelisp-mach-o--exe-chained-fixups (segment-count)
  "Return a no-fixups LC_DYLD_CHAINED_FIXUPS payload for SEGMENT-COUNT."
  (let* ((starts-off 32)
         (starts-size (+ 4 (* segment-count 4)))
         (imports-off (+ starts-off starts-size))
         (symbols-off imports-off))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((b (current-buffer)))
        (nelisp-mach-o--write-le32 b 0)           ; version
        (nelisp-mach-o--write-le32 b starts-off)
        (nelisp-mach-o--write-le32 b imports-off)
        (nelisp-mach-o--write-le32 b symbols-off)
        (nelisp-mach-o--write-le32 b 0)           ; imports_count
        (nelisp-mach-o--write-le32 b 1)           ; imports_format
        (nelisp-mach-o--write-le32 b 0)           ; symbols_format
        (nelisp-mach-o--write-le32 b 0)           ; pad
        (nelisp-mach-o--write-le32 b segment-count)
        (dotimes (_ segment-count)
          (nelisp-mach-o--write-le32 b 0))
        (buffer-substring-no-properties (point-min) (point-max))))))

;; 48-byte LC_DYLD_EXPORTS_TRIE exporting `__mh_execute_header' (addr 0)
;; and `_main' (addr 0x2d8 = file offset 728).  Pinned to the e1
;; blueprint for milestone 1 (valid while `--exe-code-off' = 728); a
;; general trie generator replaces this when code outgrows one page.
(defconst nelisp-mach-o--exe-exports-trie
  (apply #'unibyte-string
         '(#x00 #x01 #x5f #x00 #x12 #x00 #x00 #x00 #x00 #x02 #x00 #x00
           #x00 #x03 #x00 #xd8 #x05 #x00 #x00 #x02 #x5f #x6d #x68 #x5f
           #x65 #x78 #x65 #x63 #x75 #x74 #x65 #x5f #x68 #x65 #x61 #x64
           #x65 #x72 #x00 #x09 #x6d #x61 #x69 #x6e #x00 #x0d #x00 #x00)))

(defun nelisp-mach-o--exe-exports-trie (main-off)
  "Return exports trie bytes for `_main' at MAIN-OFF.
This keeps the proven clang-derived two-symbol trie shape and only patches the
ULEB128 terminal address for `_main'.  The layout currently requires a two-byte
ULEB, which covers every executable code offset used by this writer."
  (let ((addr (nelisp-mach-o--uleb128 main-off)))
    (unless (= (length addr) 2)
      (signal 'error (list :mach-o-exe-main-offset-uleb-size main-off)))
    (concat (substring nelisp-mach-o--exe-exports-trie 0 15)
            addr
            (substring nelisp-mach-o--exe-exports-trie 17))))

(defun nelisp-mach-o--uleb128 (n)
  "Return the ULEB128 unibyte encoding of non-negative integer N."
  (let ((out nil))
    (while (progn
             (let ((b (logand n #x7f)))
               (setq n (ash n -7))
               (push (if (> n 0) (logior b #x80) b) out))
             (> n 0)))
    (apply #'unibyte-string (nreverse out))))

(defun nelisp-mach-o--lc-linkedit-data (buf cmd dataoff datasize)
  "Emit a linkedit_data_command (CMD, DATAOFF, DATASIZE) into BUF."
  (nelisp-mach-o--write-le32 buf cmd)
  (nelisp-mach-o--write-le32 buf 16)
  (nelisp-mach-o--write-le32 buf dataoff)
  (nelisp-mach-o--write-le32 buf datasize))

(defun nelisp-mach-o--exe-uuid (text)
  "Derive a deterministic 16-byte UUID unibyte string from TEXT."
  (let* ((digest (secure-hash 'sha256 (nelisp-mach-o--coerce-unibyte text) nil nil t))
         (raw (substring digest 0 16))
         (b (vconcat raw)))
    ;; Set RFC-4122 version (4) / variant bits so tools accept it.
    (aset b 6 (logior (logand (aref b 6) #x0f) #x40))
    (aset b 8 (logior (logand (aref b 8) #x3f) #x80))
    (apply #'unibyte-string (append b nil))))

;;;###autoload
(defun nelisp-mach-o-exe-layout (text-size data-size bss-size
                                           &optional machine import-count)
  "Return the MH_EXECUTE file and VM layout for the given section sizes.
TEXT-SIZE is the byte length of the single __text payload (callers that
carry a read-only section concatenate it onto .text first), DATA-SIZE the
byte length of __data, and BSS-SIZE the zero-fill length of __bss.
MACHINE selects the page size (`aarch64' or `x86_64'; default `aarch64').

Returns a plist with `:ncmds', `:sizeofcmds', `:code-off', `:text-vmaddr',
`:text-filesize', `:data-off', `:data-vmaddr', `:data-filesize',
`:data-vmsize', `:bss-vmaddr', `:linkedit-off' and `:linkedit-vmaddr'.
`nelisp-mach-o--build-executable' emits exactly this layout, so a linker
can pin section addresses before any byte has been relocated; keeping both
sides on this one function is what stops the two placements from drifting.
A writable __DATA segment adds one load command, which pushes __text past
the fixed `nelisp-mach-o--exe-code-off' offset.

IMPORT-COUNT dyld imports add a __stubs section after __text, at
`:stubs-vmaddr', and a __got section at the start of __DATA, at
`:got-vmaddr'.  __data then starts at `:data-sect-vmaddr', which equals
`:data-vmaddr' when there are no imports."
  (let* ((mach (or machine 'aarch64))
         (have-data (> data-size 0))
         (have-bss (> bss-size 0))
         (nimports (or import-count 0))
         (have-imports (> nimports 0))
         (got-size (* 8 nimports))
         (have-rw (or have-data have-bss have-imports))
         (rw-nsects (+ (if have-imports 1 0)
                       (if have-data 1 0)
                       (if have-bss 1 0)))
         (rw-cmd-size (if have-rw
                          (+ nelisp-mach-o--segment-command-size
                             (* rw-nsects nelisp-mach-o--section-size))
                        0))
         (ncmds (+ nelisp-mach-o--exe-ro-ncmds (if have-rw 1 0)))
         (sizeofcmds (+ nelisp-mach-o--exe-ro-sizeofcmds rw-cmd-size
                        (if have-imports nelisp-mach-o--section-size 0)))
         ;; 16 bytes of slack after the commands leave room for the
         ;; LC_CODE_SIGNATURE `codesign' inserts later.
         (code-off (if have-rw
                       (nelisp-mach-o--align-up
                        (+ nelisp-mach-o--header-size sizeofcmds 16)
                        16)
                     nelisp-mach-o--exe-code-off))
         (vmbase nelisp-mach-o--exe-text-vmaddr)
         (page (nelisp-mach-o--exe-page-size mach))
         (stubs-off (+ code-off (nelisp-mach-o--align-up text-size 4)))
         (text-end (if have-imports
                       (+ stubs-off (* nimports nelisp-mach-o--exe-stub-size))
                     (+ code-off text-size)))
         (text-filesize (nelisp-mach-o--align-up text-end page))
         (data-off text-filesize)
         (data-vmaddr (+ vmbase text-filesize))
         (data-filesize (if (or have-data have-imports)
                            (nelisp-mach-o--align-up (+ got-size data-size) page)
                          0))
         (data-vmsize (if have-rw
                          (nelisp-mach-o--align-up
                           (+ got-size data-size bss-size) page)
                        0))
         (linkedit-off (+ data-off data-filesize))
         (linkedit-vmaddr (+ (if have-rw data-vmaddr vmbase)
                             (if have-rw data-vmsize text-filesize))))
    (list :ncmds ncmds
          :sizeofcmds sizeofcmds
          :code-off code-off
          :text-vmaddr (+ vmbase code-off)
          :text-filesize text-filesize
          :data-off data-off
          :data-vmaddr data-vmaddr
          :data-filesize data-filesize
          :data-vmsize data-vmsize
          :stubs-off (and have-imports stubs-off)
          :stubs-vmaddr (and have-imports (+ vmbase stubs-off))
          :got-vmaddr (and have-imports data-vmaddr)
          :data-sect-vmaddr (+ data-vmaddr got-size)
          :bss-vmaddr (+ data-vmaddr got-size data-size)
          :linkedit-off linkedit-off
          :linkedit-vmaddr linkedit-vmaddr)))

(defun nelisp-mach-o--build-executable (sections)
  "Build an UNSIGNED native macOS MH_EXECUTE image from SECTIONS.
Recognised keys: :text (required unibyte code), :data (optional writable
bytes), :bss-size (optional zero-fill bytes), :machine (`aarch64' or
`x86_64'), :entry-sym (optional, verified), :platform (`macos', the
default, `ios' or `ios-simulator'), :minos and :sdk (version strings),
:imports (C names bound by dyld from libSystem, aarch64 only; the caller
reaches import N at `:stubs-vmaddr' + 12 N).  Apple Silicon output still
needs an ad-hoc code signature (`codesign -s -') before it will run."
  (let* ((text (or (plist-get sections :text)
                   (error "nelisp-mach-o: :text is required")))
         (data (nelisp-mach-o--coerce-unibyte (or (plist-get sections :data) "")))
         (bss-size (or (plist-get sections :bss-size) 0))
         (machine (or (plist-get sections :machine) 'aarch64))
         (cpu-pair (nelisp-mach-o--validate-machine machine))
         (cpu-type    (car cpu-pair))
         (cpu-subtype (cdr cpu-pair))
         (text (nelisp-mach-o--coerce-unibyte text))
         (text-size (length text))
         (data-size (length data))
         (have-data (> data-size 0))
         (have-bss (> bss-size 0))
         (imports (plist-get sections :imports))
         (nimports (length imports))
         (have-imports (> nimports 0))
         (have-rw (or have-data have-bss have-imports))
         (rw-nsects (+ (if have-imports 1 0)
                       (if have-data 1 0)
                       (if have-bss 1 0)))
         (platform (nelisp-mach-o--exe-platform (plist-get sections :platform)
                                                (plist-get sections :minos)
                                                (plist-get sections :sdk)))
         (rw-cmd-size (if have-rw
                          (+ nelisp-mach-o--segment-command-size
                             (* rw-nsects nelisp-mach-o--section-size))
                        0))
         (layout (nelisp-mach-o-exe-layout text-size data-size bss-size
                                           machine nimports))
         (ncmds (plist-get layout :ncmds))
         (sizeofcmds (plist-get layout :sizeofcmds))
         (code-off (plist-get layout :code-off))
         (vmbase nelisp-mach-o--exe-text-vmaddr)
         (page (nelisp-mach-o--exe-page-size machine))
         (text-filesize (plist-get layout :text-filesize))
         (data-off (plist-get layout :data-off))
         (data-vmaddr (plist-get layout :data-vmaddr))
         (data-filesize (plist-get layout :data-filesize))
         (data-vmsize (plist-get layout :data-vmsize))
         (linkedit-off (plist-get layout :linkedit-off))
         (linkedit-vmaddr (plist-get layout :linkedit-vmaddr))
         (stubs-off (plist-get layout :stubs-off))
         (data-sect-vmaddr (plist-get layout :data-sect-vmaddr))
         (got-size (* 8 nimports))
         ;; __LINKEDIT pieces, in e1 order.
         (fixups (if have-imports
                     (nelisp-mach-o--exe-import-fixups
                      imports 4 2 (- data-vmaddr vmbase) page)
                   (nelisp-mach-o--exe-chained-fixups (if have-rw 4 3))))
         (trie (nelisp-mach-o--exe-exports-trie code-off))
         (func-starts (let ((u (nelisp-mach-o--uleb128 code-off)))
                        (concat u (make-string (- 8 (length u)) 0))))
         (fixups-off linkedit-off)
         (trie-off (+ fixups-off (length fixups)))
         (fstarts-off (+ trie-off (length trie)))
         (symoff (+ fstarts-off (length func-starts)))
         (nsyms (+ 2 nimports))
         ;; Indirect symbol table: one entry per stub, then per GOT word.
         (indirect-off (+ symoff (* nsyms nelisp-mach-o--nlist-64-size)))
         (indirect-size (* 4 2 nimports))
         (stroff (+ indirect-off indirect-size))
         (base-names " \0__mh_execute_header\0_main\0")
         (strtab (let ((s (concat base-names
                                  (mapconcat (lambda (name)
                                               (concat "_" name (string 0)))
                                             imports ""))))
                   (concat s (make-string (- (nelisp-mach-o--align-up (length s) 8)
                                             (length s)) 0))))
         (strsize (length strtab))
         (linkedit-size (- (+ stroff strsize) linkedit-off)))
    (when (and have-imports (not (eq machine 'aarch64)))
      (error "nelisp-mach-o: imports are only supported on aarch64"))
    (when (> (+ nelisp-mach-o--header-size sizeofcmds 16) code-off)
      (error "nelisp-mach-o: load commands overrun code offset"))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((b (current-buffer)))
        ;; mach_header_64
        (nelisp-mach-o--write-le32 b nelisp-mach-o--mh-magic-64)
        (nelisp-mach-o--write-le32 b cpu-type)
        (nelisp-mach-o--write-le32 b cpu-subtype)
        (nelisp-mach-o--write-le32 b nelisp-mach-o--mh-execute)
        (nelisp-mach-o--write-le32 b ncmds)            ; codesign may add one more
        (nelisp-mach-o--write-le32 b sizeofcmds)
        (nelisp-mach-o--write-le32 b nelisp-mach-o--exe-flags)
        (nelisp-mach-o--write-le32 b 0)
        ;; LC_SEGMENT_64 __PAGEZERO
        (nelisp-mach-o--write-le32 b nelisp-mach-o--lc-segment-64)
        (nelisp-mach-o--write-le32 b 72)
        (nelisp-mach-o--write-fixed-string b "__PAGEZERO" 16)
        (nelisp-mach-o--write-le64 b 0)                ; vmaddr
        (nelisp-mach-o--write-le64 b vmbase)           ; vmsize (4 GiB)
        (nelisp-mach-o--write-le64 b 0)                ; fileoff
        (nelisp-mach-o--write-le64 b 0)                ; filesize
        (nelisp-mach-o--write-le32 b 0)                ; maxprot
        (nelisp-mach-o--write-le32 b 0)                ; initprot
        (nelisp-mach-o--write-le32 b 0)                ; nsects
        (nelisp-mach-o--write-le32 b 0)                ; flags
        ;; LC_SEGMENT_64 __TEXT (+ __text section)
        (nelisp-mach-o--write-le32 b nelisp-mach-o--lc-segment-64)
        (nelisp-mach-o--write-le32 b (if have-imports 232 152))
        (nelisp-mach-o--write-fixed-string b "__TEXT" 16)
        (nelisp-mach-o--write-le64 b vmbase)
        (nelisp-mach-o--write-le64 b text-filesize)    ; vmsize
        (nelisp-mach-o--write-le64 b 0)                ; fileoff
        (nelisp-mach-o--write-le64 b text-filesize)    ; filesize
        (nelisp-mach-o--write-le32 b nelisp-mach-o--vm-prot-rx)
        (nelisp-mach-o--write-le32 b nelisp-mach-o--vm-prot-rx)
        (nelisp-mach-o--write-le32 b (if have-imports 2 1)) ; nsects
        (nelisp-mach-o--write-le32 b 0)                ; flags
        ;;   section_64 __text
        (nelisp-mach-o--write-fixed-string b "__text" 16)
        (nelisp-mach-o--write-fixed-string b "__TEXT" 16)
        (nelisp-mach-o--write-le64 b (+ vmbase code-off))  ; addr
        (nelisp-mach-o--write-le64 b text-size)            ; size
        (nelisp-mach-o--write-le32 b code-off)             ; offset
        (nelisp-mach-o--write-le32 b 2)                    ; align 2^2
        (nelisp-mach-o--write-le32 b 0)                    ; reloff
        (nelisp-mach-o--write-le32 b 0)                    ; nreloc
        (nelisp-mach-o--write-le32 b nelisp-mach-o--section-text-flags)
        (nelisp-mach-o--write-le32 b 0)                    ; reserved1
        (nelisp-mach-o--write-le32 b 0)                    ; reserved2
        (nelisp-mach-o--write-le32 b 0)                    ; reserved3
        (when have-imports
          ;;   section_64 __stubs
          (nelisp-mach-o--write-fixed-string b "__stubs" 16)
          (nelisp-mach-o--write-fixed-string b "__TEXT" 16)
          (nelisp-mach-o--write-le64 b (+ vmbase stubs-off))
          (nelisp-mach-o--write-le64 b (* nimports nelisp-mach-o--exe-stub-size))
          (nelisp-mach-o--write-le32 b stubs-off)
          (nelisp-mach-o--write-le32 b 2)
          (nelisp-mach-o--write-le32 b 0)
          (nelisp-mach-o--write-le32 b 0)
          (nelisp-mach-o--write-le32
           b (logior nelisp-mach-o--section-text-flags
                     nelisp-mach-o--s-symbol-stubs))
          (nelisp-mach-o--write-le32 b 0)                  ; indirect index
          (nelisp-mach-o--write-le32 b nelisp-mach-o--exe-stub-size)
          (nelisp-mach-o--write-le32 b 0))
        (when have-rw
          ;; LC_SEGMENT_64 __DATA (+ optional __data / __bss sections)
          (nelisp-mach-o--write-le32 b nelisp-mach-o--lc-segment-64)
          (nelisp-mach-o--write-le32 b rw-cmd-size)
          (nelisp-mach-o--write-fixed-string b "__DATA" 16)
          (nelisp-mach-o--write-le64 b data-vmaddr)
          (nelisp-mach-o--write-le64 b data-vmsize)
          (nelisp-mach-o--write-le64 b data-off)
          (nelisp-mach-o--write-le64 b data-filesize)
          (nelisp-mach-o--write-le32 b nelisp-mach-o--vm-prot-rw)
          (nelisp-mach-o--write-le32 b nelisp-mach-o--vm-prot-rw)
          (nelisp-mach-o--write-le32 b rw-nsects)
          (nelisp-mach-o--write-le32 b 0)
          (when have-imports
            (nelisp-mach-o--write-fixed-string b "__got" 16)
            (nelisp-mach-o--write-fixed-string b "__DATA" 16)
            (nelisp-mach-o--write-le64 b data-vmaddr)
            (nelisp-mach-o--write-le64 b got-size)
            (nelisp-mach-o--write-le32 b data-off)
            (nelisp-mach-o--write-le32 b 3)
            (nelisp-mach-o--write-le32 b 0)
            (nelisp-mach-o--write-le32 b 0)
            (nelisp-mach-o--write-le32 b nelisp-mach-o--s-non-lazy-symbol-pointers)
            (nelisp-mach-o--write-le32 b nimports)         ; indirect index
            (nelisp-mach-o--write-le32 b 0)
            (nelisp-mach-o--write-le32 b 0))
          (when have-data
            (nelisp-mach-o--write-fixed-string b "__data" 16)
            (nelisp-mach-o--write-fixed-string b "__DATA" 16)
            (nelisp-mach-o--write-le64 b data-sect-vmaddr)
            (nelisp-mach-o--write-le64 b data-size)
            (nelisp-mach-o--write-le32 b (+ data-off got-size))
            (nelisp-mach-o--write-le32 b 3)
            (nelisp-mach-o--write-le32 b 0)
            (nelisp-mach-o--write-le32 b 0)
            (nelisp-mach-o--write-le32 b 0)
            (nelisp-mach-o--write-le32 b 0)
            (nelisp-mach-o--write-le32 b 0)
            (nelisp-mach-o--write-le32 b 0))
          (when have-bss
            (nelisp-mach-o--write-fixed-string b "__bss" 16)
            (nelisp-mach-o--write-fixed-string b "__DATA" 16)
            (nelisp-mach-o--write-le64 b (+ data-sect-vmaddr data-size))
            (nelisp-mach-o--write-le64 b bss-size)
            (nelisp-mach-o--write-le32 b 0)
            (nelisp-mach-o--write-le32 b 3)
            (nelisp-mach-o--write-le32 b 0)
            (nelisp-mach-o--write-le32 b 0)
            (nelisp-mach-o--write-le32 b 1) ; S_ZEROFILL
            (nelisp-mach-o--write-le32 b 0)
            (nelisp-mach-o--write-le32 b 0)
            (nelisp-mach-o--write-le32 b 0)))
        ;; LC_SEGMENT_64 __LINKEDIT
        (nelisp-mach-o--write-le32 b nelisp-mach-o--lc-segment-64)
        (nelisp-mach-o--write-le32 b 72)
        (nelisp-mach-o--write-fixed-string b "__LINKEDIT" 16)
        (nelisp-mach-o--write-le64 b linkedit-vmaddr)       ; vmaddr
        (nelisp-mach-o--write-le64 b (nelisp-mach-o--align-up linkedit-size page)) ; vmsize
        (nelisp-mach-o--write-le64 b linkedit-off)         ; fileoff
        (nelisp-mach-o--write-le64 b linkedit-size)        ; filesize
        (nelisp-mach-o--write-le32 b nelisp-mach-o--vm-prot-r)
        (nelisp-mach-o--write-le32 b nelisp-mach-o--vm-prot-r)
        (nelisp-mach-o--write-le32 b 0)
        (nelisp-mach-o--write-le32 b 0)
        ;; LC_DYLD_CHAINED_FIXUPS / LC_DYLD_EXPORTS_TRIE
        (nelisp-mach-o--lc-linkedit-data b nelisp-mach-o--lc-dyld-chained-fixups
                                         fixups-off (length fixups))
        (nelisp-mach-o--lc-linkedit-data b nelisp-mach-o--lc-dyld-exports-trie
                                         trie-off (length trie))
        ;; LC_SYMTAB
        (nelisp-mach-o--write-le32 b nelisp-mach-o--lc-symtab)
        (nelisp-mach-o--write-le32 b 24)
        (nelisp-mach-o--write-le32 b symoff)
        (nelisp-mach-o--write-le32 b nsyms)
        (nelisp-mach-o--write-le32 b stroff)
        (nelisp-mach-o--write-le32 b strsize)
        ;; LC_DYSYMTAB (iextdefsym 0 / nextdefsym 2 / iundefsym 2)
        (nelisp-mach-o--write-le32 b nelisp-mach-o--lc-dysymtab)
        (nelisp-mach-o--write-le32 b 80)
        (nelisp-mach-o--write-le32 b 0) (nelisp-mach-o--write-le32 b 0)  ; ilocal nlocal
        (nelisp-mach-o--write-le32 b 0) (nelisp-mach-o--write-le32 b 2)  ; iextdef nextdef
        (nelisp-mach-o--write-le32 b 2)                                  ; iundef
        (nelisp-mach-o--write-le32 b nimports)                           ; nundef
        (dotimes (_ 6) (nelisp-mach-o--write-le32 b 0))                  ; toc..extrel
        (nelisp-mach-o--write-le32 b (if have-imports indirect-off 0))
        (nelisp-mach-o--write-le32 b (* 2 nimports))
        (dotimes (_ 4) (nelisp-mach-o--write-le32 b 0))                  ; extrel..nlocrel
        ;; LC_LOAD_DYLINKER /usr/lib/dyld
        (nelisp-mach-o--write-le32 b nelisp-mach-o--lc-load-dylinker)
        (nelisp-mach-o--write-le32 b 32)
        (nelisp-mach-o--write-le32 b 12)                ; name offset
        (nelisp-mach-o--write-fixed-string b "/usr/lib/dyld" 20)
        ;; LC_UUID
        (nelisp-mach-o--write-le32 b nelisp-mach-o--lc-uuid)
        (nelisp-mach-o--write-le32 b 24)
        (nelisp-mach-o--write-bytes b (nelisp-mach-o--exe-uuid text))
        ;; LC_BUILD_VERSION (1 tool)
        (nelisp-mach-o--write-le32 b nelisp-mach-o--lc-build-version)
        (nelisp-mach-o--write-le32 b 32)
        (nelisp-mach-o--write-le32 b (nth 0 platform))
        (nelisp-mach-o--write-le32 b (nth 1 platform))
        (nelisp-mach-o--write-le32 b (nth 2 platform))
        (nelisp-mach-o--write-le32 b 1)                 ; ntools
        (nelisp-mach-o--write-le32 b 3)                 ; TOOL_LD
        (nelisp-mach-o--write-le32 b #x04F20800)        ; tool version 1266.8.0
        ;; LC_SOURCE_VERSION
        (nelisp-mach-o--write-le32 b nelisp-mach-o--lc-source-version)
        (nelisp-mach-o--write-le32 b 16)
        (nelisp-mach-o--write-le64 b 0)
        ;; LC_MAIN (entryoff = code offset)
        (nelisp-mach-o--write-le32 b nelisp-mach-o--lc-main)
        (nelisp-mach-o--write-le32 b 24)
        (nelisp-mach-o--write-le64 b code-off)          ; entryoff
        (nelisp-mach-o--write-le64 b 0)                 ; stacksize
        ;; LC_LOAD_DYLIB /usr/lib/libSystem.B.dylib
        (nelisp-mach-o--write-le32 b nelisp-mach-o--lc-load-dylib)
        (nelisp-mach-o--write-le32 b 56)
        (nelisp-mach-o--write-le32 b 24)                ; name offset
        (nelisp-mach-o--write-le32 b 2)                 ; timestamp
        (nelisp-mach-o--write-le32 b #x054C0000)        ; current version 1356.0.0
        (nelisp-mach-o--write-le32 b #x00010000)        ; compat version 1.0.0
        (nelisp-mach-o--write-fixed-string b "/usr/lib/libSystem.B.dylib" 32)
        ;; LC_FUNCTION_STARTS / LC_DATA_IN_CODE
        (nelisp-mach-o--lc-linkedit-data b nelisp-mach-o--lc-function-starts
                                         fstarts-off (length func-starts))
        (nelisp-mach-o--lc-linkedit-data b nelisp-mach-o--lc-data-in-code
                                         symoff 0)
        ;; pad header+commands up to the code offset
        (let ((pad (- code-off (buffer-size))))
          (when (< pad 0) (error "nelisp-mach-o: command region overflow"))
          (nelisp-mach-o--write-pad b pad))
        ;; __text, __stubs + page padding
        (nelisp-mach-o--write-bytes b text)
        (when have-imports
          (nelisp-mach-o--write-pad b (- stubs-off (buffer-size)))
          (nelisp-mach-o--write-bytes
           b (nelisp-mach-o--exe-stubs nimports (+ vmbase stubs-off)
                                       data-vmaddr)))
        (nelisp-mach-o--write-pad b (- text-filesize (buffer-size)))
        ;; __DATA file-backed payload, if present.  __bss is zero-fill only.
        (when (or have-data have-imports)
          (when have-imports
            (nelisp-mach-o--write-bytes b (nelisp-mach-o--exe-got nimports)))
          (nelisp-mach-o--write-bytes b data)
          (nelisp-mach-o--write-pad b (- (+ data-off data-filesize)
                                         (buffer-size))))
        ;; __LINKEDIT
        (nelisp-mach-o--write-bytes b fixups)
        (nelisp-mach-o--write-bytes b trie)
        (nelisp-mach-o--write-bytes b func-starts)
        ;; nlist_64[]: __mh_execute_header, _main
        (nelisp-mach-o--write-le32 b 2)                 ; n_strx
        (insert (unibyte-string #x0f 1)) (nelisp-mach-o--write-le16 b #x10)
        (nelisp-mach-o--write-le64 b vmbase)
        (nelisp-mach-o--write-le32 b 22)
        (insert (unibyte-string #x0f 1)) (nelisp-mach-o--write-le16 b 0)
        (nelisp-mach-o--write-le64 b (+ vmbase code-off))
        ;; Undefined imports from library ordinal 1.
        (let ((strx (length base-names)))
          (dolist (name imports)
            (nelisp-mach-o--write-le32 b strx)
            (insert (unibyte-string #x01 0))
            (nelisp-mach-o--write-le16 b #x0100)
            (nelisp-mach-o--write-le64 b 0)
            (setq strx (+ strx (length name) 2))))
        (dotimes (_ 2)
          (dotimes (i nimports)
            (nelisp-mach-o--write-le32 b (+ 2 i))))
        (nelisp-mach-o--write-bytes b strtab)
        (buffer-substring-no-properties (point-min) (point-max))))))

;;;###autoload
(defun nelisp-mach-o-write-executable (file-path sections)
  "Emit an UNSIGNED native macOS MH_EXECUTE to FILE-PATH.
SECTIONS keys: :text (unibyte code, required), :data (optional writable
bytes), :bss-size (optional zero-fill length), :machine (`aarch64' or
`x86_64'), :entry-sym (optional), and :platform, :minos, :sdk and
:imports as in `nelisp-mach-o--build-executable'.  :data and :bss-size become the __data
and __bss sections of a writable __DATA segment; use
`nelisp-mach-o-exe-layout' to learn where they land.  Sign arm64 output
with `codesign -s -' on macOS before running.  See
`nelisp-mach-o--build-executable'.
The file is written with mode #o755 (= +x bit set, mirroring the ELF
executable writer)."
  (let ((bytes (nelisp-mach-o--build-executable sections))
        (coding-system-for-write 'no-conversion))
    (write-region bytes nil file-path nil 'silent)
    (set-file-modes file-path #o755)
    file-path))

;;;###autoload
(defun nelisp-mach-o-write-binary (file-path sections)
  "Emit a Mach-O 64-bit MH_OBJECT file to FILE-PATH from SECTIONS.
SECTIONS matches the ELF writer's plist contract for the ET_REL case:
  :text       unibyte instruction bytes (required)
  :symbols    list of symbol plists (required); `:section undef'
              entries become N_UNDF|N_EXT imports
  :relocs     optional list of reloc plists (:offset :type :symbol
              :addend) in the assembler/linker vocabulary; emitted
              as relocation_info records of the section named by the
              reloc's :section (aarch64 only)
  :minos      minimum macOS version, a string (default 11.0)
  :machine    `aarch64' or `x86_64' (required)
  :entry-sym  optional symbol name used only for verification"
  (let ((bytes (nelisp-mach-o--build-bytes sections))
        (coding-system-for-write 'no-conversion))
    (write-region bytes nil file-path nil 'silent)
    file-path))

(provide 'nelisp-mach-o-write)

;;; nelisp-mach-o-write.el ends here

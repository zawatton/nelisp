;;; nelisp-elf-shared.el --- Write ELF shared libraries -*- lexical-binding: t; -*-

;;; Commentary:

;; Turns one x86-64 link unit into an ET_DYN library, without a system
;; linker.  File offsets equal virtual addresses.  The image is
;;
;;   R    ELF header, .gnu.hash, .dynsym, .dynstr, .gnu.version*, .rela.dyn
;;   RX   .plt, .text
;;   R    .rodata
;;   RW   .dynamic, .got (read-only after relocation), .data, .bss
;;
;; Only the exports and the imports are in the dynamic symbol table.  Calls
;; to imports go through a stub that jumps through its .got word.  The
;; library asks for immediate binding, so the loader fills every word and
;; then protects .dynamic and .got.  There is no .eh_frame; Doc 257 says why.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'nelisp-elf-write)

(defconst nelisp-elf-shared--page #x1000 "Segment alignment.")
(defconst nelisp-elf-shared--stub-size 16 "Size of one import stub.")

(defun nelisp-elf-shared--gnu-hash (name)
  "Return the GNU hash of the ASCII string NAME."
  (let ((hash 5381))
    (dolist (byte (append name nil))
      (setq hash (logand (+ (* hash 33) byte) #xffffffff)))
    hash))

(defun nelisp-elf-shared--symbol (name-offset section value size)
  "Return a global function Elf64_Sym; SECTION zero is an undefined one."
  (concat (nelisp-elf--u32le name-offset)
          (unibyte-string (nelisp-elf-sym-info nelisp-elf--stb-global nelisp-elf--stt-func) 0)
          (nelisp-elf--u16le section)
          (nelisp-elf--u64le value) (nelisp-elf--u64le size)))

(defun nelisp-elf-shared--rela (offset symbol type addend)
  "Return an Elf64_Rela at OFFSET for dynamic SYMBOL index, TYPE and ADDEND."
  (concat (nelisp-elf--u64le offset) (nelisp-elf--u32le type)
          (nelisp-elf--u32le symbol) (nelisp-elf--u64le addend)))

(defun nelisp-elf-shared--hash-table (hashes bucket-count first)
  "Return .gnu.hash for HASHES, sorted by bucket, of symbols from FIRST on."
  (let* ((count (length hashes))
         (mask-words (let ((n 1)) (while (< (* n 64) (* count 8)) (setq n (* n 2))) n))
         (shift 6)
         (bloom (make-vector (* 2 mask-words) 0))
         (buckets (make-vector bucket-count 0))
         (index 0) chain)
    (while hashes
      (let* ((hash (car hashes)) (bucket (% hash bucket-count))
             (word (* 2 (logand (/ hash 64) (1- mask-words)))))
        ;; The filter words have 64 bits; they are kept as two halves here.
        (dolist (bit (list (% hash 64) (% (ash hash (- shift)) 64)))
          (let ((half (+ word (/ bit 32))))
            (aset bloom half (logior (aref bloom half) (ash 1 (% bit 32))))))
        (when (zerop (aref buckets bucket)) (aset buckets bucket (+ first index)))
        (push (nelisp-elf--u32le
               (if (and (cdr hashes) (= (% (cadr hashes) bucket-count) bucket))
                   (logand hash #xfffffffe)
                 (logior hash 1)))
              chain))
      (setq hashes (cdr hashes) index (1+ index)))
    (concat (nelisp-elf--u32le bucket-count) (nelisp-elf--u32le first)
            (nelisp-elf--u32le mask-words) (nelisp-elf--u32le shift)
            (mapconcat #'nelisp-elf--u32le bloom "")
            (mapconcat #'nelisp-elf--u32le buckets "")
            (apply #'concat (nreverse chain)))))

(defun nelisp-elf-shared--version-definitions (soname node strings)
  "Return .gnu.version_d with the base version SONAME and the version NODE.
STRINGS maps names to string table offsets."
  (let ((entry (lambda (flags index name next)
                 (concat (nelisp-elf--u16le 1) (nelisp-elf--u16le flags)
                         (nelisp-elf--u16le index) (nelisp-elf--u16le 1)
                         (nelisp-elf--u32le (nelisp-elf--elf-hash name))
                         (nelisp-elf--u32le 20) (nelisp-elf--u32le next)
                         (nelisp-elf--u32le (cdr (assoc name strings)))
                         (nelisp-elf--u32le 0)))))
    (concat (funcall entry 1 1 soname 28) (funcall entry 0 2 node 0))))

(defun nelisp-elf-shared--version-needs (needs strings)
  "Return .gnu.version_r for NEEDS, a list of (SONAME (VERSION . INDEX)...).
STRINGS maps names to string table offsets."
  (let (chunks)
    (while needs
      (let ((need (car needs)))
        (push (concat (nelisp-elf--u16le 1) (nelisp-elf--u16le (length (cdr need)))
                      (nelisp-elf--u32le (cdr (assoc (car need) strings)))
                      (nelisp-elf--u32le 16)
                      (nelisp-elf--u32le (if (cdr needs) (* 16 (length need)) 0)))
              chunks)
        (let ((versions (cdr need)))
          (while versions
            (push (concat (nelisp-elf--u32le (nelisp-elf--elf-hash (caar versions)))
                          (nelisp-elf--u16le 0) (nelisp-elf--u16le (cdar versions))
                          (nelisp-elf--u32le (cdr (assoc (caar versions) strings)))
                          (nelisp-elf--u32le (if (cdr versions) 16 0)))
                  chunks)
            (setq versions (cdr versions)))))
      (setq needs (cdr needs)))
    (apply #'concat (nreverse chunks))))

(defun nelisp-elf-shared--splice (bytes patches)
  "Return BYTES with PATCHES, a list of (OFFSET . REPLACEMENT), applied."
  (let ((position 0) chunks)
    (dolist (patch (sort (copy-sequence patches) (lambda (a b) (< (car a) (car b)))))
      (unless (<= position (car patch) (+ (car patch) (length (cdr patch))) (length bytes))
        (error "nelisp-elf-shared: relocation outside its section: %S" (car patch)))
      (push (substring bytes position (car patch)) chunks)
      (push (cdr patch) chunks)
      (setq position (+ (car patch) (length (cdr patch)))))
    (push (substring bytes position) chunks)
    (apply #'concat (nreverse chunks))))

(defun nelisp-elf-shared--rel32 (value symbol)
  "Return VALUE, the distance to SYMBOL, as a signed 32-bit field."
  (unless (<= (- #x80000000) value #x7fffffff)
    (error "nelisp-elf-shared: %s is out of range" symbol))
  (nelisp-elf--u32le value))

(defun nelisp-elf-shared--imports (imports)
  "Number the symbols of IMPORTS, a list of (SONAME NAME-or-NAME@VERSION...).
Return (SYMBOLS NEEDS): SYMBOLS lists (NAME . VERSION-INDEX) and NEEDS is
the argument of `nelisp-elf-shared--version-needs'."
  (let ((next 3) symbols needs)
    (dolist (import imports)
      (let (versions)
        (dolist (spelling (cdr import))
          (let* ((parts (split-string spelling "@")) (version (cadr parts)))
            (when (and version (not (assoc version versions)))
              (push (cons version next) versions)
              (setq next (1+ next)))
            (push (cons (car parts) (if version (cdr (assoc version versions)) 1)) symbols)))
        (when versions (push (cons (car import) (nreverse versions)) needs))))
    (list (nreverse symbols) (nreverse needs))))

(cl-defun nelisp-elf-shared-bytes (unit &key exports imports soname version init fini nodelete)
  "Return the shared library made from the x86-64 link UNIT.
UNIT has the keys of `nelisp-aot-compile-to-link-unit'.  EXPORTS lists the
public function names.  IMPORTS lists (SONAME SYMBOL...), where a symbol may
be \"NAME@VERSION\".  SONAME is this library's own name and VERSION the
symbol version of its exports.  INIT and FINI name functions of UNIT that
the loader runs.  NODELETE pins the library for the lifetime of the process."
  (let* ((page nelisp-elf-shared--page)
         (align #'nelisp-elf--align-up)
         (text (nelisp-elf--coerce-unibyte (plist-get unit :text)))
         (rodata (nelisp-elf--coerce-unibyte (or (plist-get unit :rodata) "")))
         (data (nelisp-elf--coerce-unibyte (or (plist-get unit :data) "")))
         (bss-size (or (plist-get unit :bss-size) 0))
         (definitions (make-hash-table :test 'equal))
         (import-data (nelisp-elf-shared--imports imports))
         (import-symbols (nth 0 import-data))
         (needs (nth 1 import-data))
         (import-count (length import-symbols))
         (first-export (1+ import-count))
         (bucket-count (max 1 (/ (length exports) 2)))
         (sorted (sort (mapcar (lambda (name) (cons name (nelisp-elf-shared--gnu-hash name)))
                               exports)
                       (lambda (a b)
                         (let ((x (% (cdr a) bucket-count)) (y (% (cdr b) bucket-count)))
                           (or (< x y) (and (= x y) (string< (car a) (car b))))))))
         (table (nelisp-elf-build-dynstr
                 (append (mapcar #'car imports) (list soname version)
                         (mapcar #'car import-symbols) (mapcar #'car sorted)
                         (cl-loop for need in needs append (mapcar #'car (cdr need))))))
         (dynstr (car table))
         (strings (cdr table))
         (hash (nelisp-elf-shared--hash-table (mapcar #'cdr sorted) bucket-count first-export))
         (versym (concat (nelisp-elf--u16le 0)
                         (mapconcat (lambda (symbol) (nelisp-elf--u16le (cdr symbol)))
                                    import-symbols "")
                         (mapconcat (lambda (_) (nelisp-elf--u16le 2)) sorted "")))
         (verdef (nelisp-elf-shared--version-definitions soname version strings))
         (verneed (nelisp-elf-shared--version-needs needs strings))
         (data-relocs (cl-remove-if-not (lambda (r) (eq (plist-get r :section) 'data))
                                        (plist-get unit :relocs)))
         (text-relocs (cl-remove-if (lambda (r) (eq (plist-get r :section) 'data))
                                    (plist-get unit :relocs)))
         (header-size (+ nelisp-elf--ehdr-size
                         (* nelisp-elf--phdr-size (if (equal rodata "") 6 7))))
         (hash-at (funcall align header-size 8))
         (dynsym-at (funcall align (+ hash-at (length hash)) 8))
         (dynsym-size (* nelisp-elf--sym-size (+ first-export (length sorted))))
         (dynstr-at (+ dynsym-at dynsym-size))
         (versym-at (funcall align (+ dynstr-at (length dynstr)) 2))
         (verdef-at (funcall align (+ versym-at (length versym)) 8))
         (verneed-at (funcall align (+ verdef-at (length verdef)) 8))
         (rela-at (funcall align (+ verneed-at (length verneed)) 8))
         (rela-size (* nelisp-elf--rela-size (+ import-count (length data-relocs))))
         (read-end (+ rela-at rela-size))
         (plt-at (funcall align read-end page))
         (plt-size (* nelisp-elf-shared--stub-size import-count))
         (text-at (funcall align (+ plt-at plt-size) 64))
         (text-end (+ text-at (length text)))
         (rodata-at (funcall align text-end (if (equal rodata "") 1 page)))
         (rodata-end (+ rodata-at (length rodata)))
         (got-size (* 8 import-count))
         (relative-count (cl-count-if-not (lambda (r) (assoc (plist-get r :symbol) import-symbols))
                                          data-relocs))
         (address (lambda (name)
                    (let ((entry (gethash name definitions)))
                      (unless entry (error "nelisp-elf-shared: undefined symbol %s" name))
                      (cdr entry))))
         (dynamic
          (lambda ()
            (append
             (mapcar (lambda (import) (cons 1 (cdr (assoc (car import) strings)))) imports)
             (list (cons 14 (cdr (assoc soname strings))))
             (and init (list (cons 12 (funcall address init))))
             (and fini (list (cons 13 (funcall address fini))))
             (list (cons #x6ffffef5 hash-at) (cons 5 dynstr-at) (cons 6 dynsym-at)
                   (cons 10 (length dynstr)) (cons 11 nelisp-elf--sym-size))
             (and (> rela-size 0)
                  (list (cons 7 rela-at) (cons 8 rela-size) (cons 9 nelisp-elf--rela-size)))
             (list (cons 30 8)          ; DF_BIND_NOW
                   (cons #x6ffffffb (if nodelete 9 1)) ; DF_1_NOW | DF_1_NODELETE
                   (cons #x6ffffffc verdef-at) (cons #x6ffffffd 2))
             (and needs (list (cons #x6ffffffe verneed-at) (cons #x6fffffff (length needs))))
             (list (cons #x6ffffff0 versym-at))
             (and (> relative-count 0) (list (cons #x6ffffff9 relative-count)))
             (list (cons 0 0)))))
         dynamic-size relro-at got-at relro-end data-at bss-at image-end)
    (unless (memq (or (plist-get unit :machine) 'x86_64) '(x86_64 x86-64))
      (error "nelisp-elf-shared: only x86-64 is supported"))
    (unless (and exports soname version)
      (error "nelisp-elf-shared: :exports, :soname and :version are required"))
    ;; Do not treat a relocation against another section as a text offset.
    (dolist (reloc (plist-get unit :relocs))
      (unless (memq (or (plist-get reloc :section) 'text) '(text data))
        (error "nelisp-elf-shared: unsupported relocation section %S"
               (plist-get reloc :section))))
    ;; A first pass with provisional addresses fixes the number of entries.
    (dolist (symbol (plist-get unit :symbols))
      (unless (eq (plist-get symbol :section) 'undef)
        (puthash (plist-get symbol :name) (cons symbol 0) definitions)))
    (setq dynamic-size (* 16 (length (funcall dynamic)))
          ;; The protected part ends on a page boundary, where .data starts.
          relro-end (let ((size (+ dynamic-size got-size)))
                      (+ (funcall align rodata-end page) (funcall align size page)))
          got-at (- relro-end got-size)
          relro-at (logand (- got-at dynamic-size) -16)
          data-at relro-end
          bss-at (funcall align (+ data-at (length data)) 64)
          image-end (if (> bss-size 0) (+ bss-at bss-size) (+ data-at (length data))))
    (maphash (lambda (name entry)
               (puthash name
                        (cons (car entry)
                              (+ (or (plist-get (car entry) :value) 0)
                                 (pcase (or (plist-get (car entry) :section) 'text)
                                   ('text text-at) ('rodata rodata-at) ('data data-at) ('bss bss-at)
                                   (other (error "nelisp-elf-shared: unknown section %S" other)))))
                        definitions))
             (copy-hash-table definitions))
    (let* ((dynsym-index (make-hash-table :test 'equal))
           (_ (let ((i 0))
                (dolist (symbol import-symbols)
                  (setq i (1+ i))
                  (when (or (gethash (car symbol) dynsym-index) (gethash (car symbol) definitions))
                    (error "nelisp-elf-shared: conflicting import %s" (car symbol)))
                  (puthash (car symbol) i dynsym-index))))
           (stub (lambda (name)
                   (+ plt-at (* nelisp-elf-shared--stub-size (1- (gethash name dynsym-index))))))
           ;; .text follows five fixed sections and up to three optional ones.
           (text-section (+ 6 (if needs 1 0) (if (> rela-size 0) 1 0)
                            (if (> import-count 0) 1 0)))
           (code
            (nelisp-elf-shared--splice
             text
             (mapcar
              (lambda (reloc)
                (let* ((name (plist-get reloc :symbol))
                       (type (plist-get reloc :type))
                       (offset (plist-get reloc :offset))
                       (imported (gethash name dynsym-index)))
                  (unless (or (eq type 'plt32) (and (eq type 'pc32) (not imported)))
                    (error "nelisp-elf-shared: unsupported %S reference to %s" type name))
                  (cons offset
                        (nelisp-elf-shared--rel32
                         (- (+ (if imported (funcall stub name) (funcall address name))
                               (or (plist-get reloc :addend) 0))
                            (+ text-at offset))
                         name))))
              text-relocs)))
           (plt (apply #'concat
                       (cl-loop for i below import-count collect
                                (concat (unibyte-string #xff #x25) ; jmp *got(%rip)
                                        (nelisp-elf-shared--rel32
                                         (- (+ got-at (* 8 i))
                                            (+ plt-at (* nelisp-elf-shared--stub-size i) 6))
                                         ".got")
                                        (apply #'unibyte-string ; int3
                                               (make-list (- nelisp-elf-shared--stub-size 6) #xcc))))))
           (relative nil) (symbolic nil)
           (data (nelisp-elf-shared--splice
                  data
                  (mapcar
                   (lambda (reloc)
                     (let* ((name (plist-get reloc :symbol))
                            (offset (plist-get reloc :offset))
                            (addend (or (plist-get reloc :addend) 0))
                            (imported (gethash name dynsym-index))
                            (value (if imported addend (+ (funcall address name) addend))))
                       (unless (eq (plist-get reloc :type) 'abs64)
                         (error "nelisp-elf-shared: unsupported data relocation %S" reloc))
                       (if imported
                           (push (nelisp-elf-shared--rela (+ data-at offset) imported
                                                          nelisp-elf--r-x86-64-64 addend)
                                 symbolic)
                         (push (nelisp-elf-shared--rela (+ data-at offset) 0 8 value) relative))
                       (cons offset (nelisp-elf--u64le (if imported 0 value)))))
                   data-relocs)))
           (rela (concat (apply #'concat (nreverse relative)) ; DT_RELACOUNT counts these
                         (apply #'concat (nreverse symbolic))
                         (apply #'concat
                                (cl-loop for i below import-count collect
                                         (nelisp-elf-shared--rela
                                          (+ got-at (* 8 i)) (1+ i)
                                          nelisp-elf--r-x86-64-glob-dat 0)))))
           (dynsym
            (concat
             (make-string nelisp-elf--sym-size 0)
             (mapconcat (lambda (symbol)
                          (nelisp-elf-shared--symbol (cdr (assoc (car symbol) strings)) 0 0 0))
                        import-symbols "")
             (mapconcat (lambda (export)
                          (let ((entry (gethash (car export) definitions)))
                            (unless (and entry (eq (plist-get (car entry) :section) 'text))
                              (error "nelisp-elf-shared: %s is not a function" (car export)))
                            (nelisp-elf-shared--symbol
                             (cdr (assoc (car export) strings)) text-section (cdr entry)
                             (or (plist-get (car entry) :size) 0))))
                        sorted "")))
           (dynamic-bytes (mapconcat (lambda (entry) (nelisp-elf-dyn-bytes (car entry) (cdr entry)))
                                     (funcall dynamic) ""))
           ;; (NAME TYPE FLAGS ADDRESS CONTENTS-or-SIZE LINK INFO ALIGN ENTRY-SIZE)
           (sections
            (append
             (list (list ".gnu.hash" #x6ffffff6 2 hash-at hash 2 0 8 0)
                   (list ".dynsym" 11 2 dynsym-at dynsym 3 1 8 24)
                   (list ".dynstr" 3 2 dynstr-at dynstr 0 0 1 0)
                   (list ".gnu.version" #x6fffffff 2 versym-at versym 2 0 2 2)
                   (list ".gnu.version_d" #x6ffffffd 2 verdef-at verdef 3 2 8 0))
             (list (and needs (list ".gnu.version_r" #x6ffffffe 2 verneed-at verneed
                                    3 (length needs) 8 0))
                   (and (> rela-size 0) (list ".rela.dyn" 4 2 rela-at rela 2 0 8 24))
                   (and (> import-count 0) (list ".plt" 1 6 plt-at plt 0 0 16 16))
                   (list ".text" 1 6 text-at code 0 0 64 0)
                   (and (not (equal rodata "")) (list ".rodata" 1 2 rodata-at rodata 0 0 (or (plist-get unit :rodata-alignment) 64) 0))
                   (list ".dynamic" 6 3 relro-at dynamic-bytes 3 0 16 16)
                   (and (> import-count 0)
                        (list ".got" 1 3 got-at (make-string got-size 0) 0 0 8 8))
                   (and (not (equal data "")) (list ".data" 1 3 data-at data 0 0 64 0))
                   (and (> bss-size 0) (list ".bss" 8 3 bss-at bss-size 0 0 64 0))))))
      (setq sections (delq nil sections))
      (nelisp-elf-shared--image
       sections
       (append
        (list (list 1 4 0 read-end)
              (list 1 5 plt-at (- text-end plt-at)))
        (and (not (equal rodata "")) (list (list 1 4 rodata-at (length rodata))))
        (list (list 1 6 relro-at (- (if (equal data "") relro-end (+ data-at (length data)))
                                    relro-at)
                    (- image-end relro-at))
              (list 2 6 relro-at dynamic-size nil 8)
              (list #x6474e552 4 relro-at (- relro-end relro-at) nil 1)
              (list #x6474e551 6 0 0 nil 16)))))))

(defun nelisp-elf-shared--image (sections segments)
  "Lay out SECTIONS at their addresses and return the ELF file.
Each of SEGMENTS is (TYPE FLAGS ADDRESS FILE-SIZE [MEMORY-SIZE ALIGN])."
  (let* ((names (nelisp-elf-build-dynstr (append (mapcar #'car sections) '(".shstrtab"))))
         (name-offsets (cdr names))
         (position (+ nelisp-elf--ehdr-size (* nelisp-elf--phdr-size (length segments))))
         (body nil) (headers (list (make-string nelisp-elf--shdr-size 0)))
         names-at)
    (cl-flet ((place (at bytes)
                (unless (>= at position)
                  (error "nelisp-elf-shared: overlapping parts at %#x" at))
                (when (multibyte-string-p bytes)
                  (error "nelisp-elf-shared: multibyte contents at %#x" at))
                (push (make-string (- at position) 0) body)
                (push bytes body)
                (setq position (+ at (string-bytes bytes))))
              (header (name type flags address offset size link info alignment entry)
                (push (concat (nelisp-elf--u32le (cdr (assoc name name-offsets)))
                              (nelisp-elf--u32le type)
                              (mapconcat #'nelisp-elf--u64le (list flags address offset size) "")
                              (nelisp-elf--u32le link) (nelisp-elf--u32le info)
                              (nelisp-elf--u64le alignment) (nelisp-elf--u64le entry))
                      headers)))
      (dolist (section sections)
        (cl-destructuring-bind (name type flags address contents link info alignment entry) section
          (let ((offset (if (stringp contents) address position)))
            (when (stringp contents) (place address contents))
            (header name type flags address offset
                    (if (stringp contents) (string-bytes contents) contents)
                    link info alignment entry))))
      (setq names-at position)
      (place names-at (car names))
      (header ".shstrtab" 3 0 0 names-at (string-bytes (car names)) 0 0 1 0)
      (let ((table-at (nelisp-elf--align-up position 8)))
        (place table-at (apply #'concat (nreverse headers)))
        (concat
         (unibyte-string #x7f ?E ?L ?F 2 1 1 0 0 0 0 0 0 0 0 0)
         (nelisp-elf--u16le nelisp-elf--et-dyn) (nelisp-elf--u16le nelisp-elf--em-x86-64)
         (nelisp-elf--u32le 1) (nelisp-elf--u64le 0)
         (nelisp-elf--u64le nelisp-elf--ehdr-size) (nelisp-elf--u64le table-at)
         (nelisp-elf--u32le 0) (nelisp-elf--u16le nelisp-elf--ehdr-size)
         (nelisp-elf--u16le nelisp-elf--phdr-size) (nelisp-elf--u16le (length segments))
         (nelisp-elf--u16le nelisp-elf--shdr-size)
         (nelisp-elf--u16le (+ 2 (length sections))) (nelisp-elf--u16le (1+ (length sections)))
         (mapconcat (lambda (segment)
                      (cl-destructuring-bind (type flags address size &optional memory alignment)
                          segment
                        (nelisp-elf--dyn-phdr type flags address address size (or memory size)
                                              (or alignment nelisp-elf-shared--page))))
                    segments "")
         (apply #'concat (nreverse body)))))))

(defun nelisp-elf-shared-read (file)
  "Return (SONAME . NAMES) of the ELF shared library FILE.
SONAME is nil when the file has none.  NAMES are its defined dynamic symbols."
  (let* ((bytes (nelisp-elf-read-file-bytes file)))
    (unless (and (> (length bytes) 64) (equal (substring bytes 0 4) (unibyte-string #x7f ?E ?L ?F))
                 (= (nelisp-elf--read-le16 bytes 16) nelisp-elf--et-dyn)
                 (= (nelisp-elf--read-le16 bytes 18) nelisp-elf--em-x86-64))
      (error "Not an x86-64 ELF shared library: %s" file))
    (let* ((headers (nelisp-elf--section-headers bytes))
           (dynstr (nelisp-elf--section-by-name headers ".dynstr"))
           (dynsym (nelisp-elf--section-by-name headers ".dynsym"))
           (dynamic (nelisp-elf--section-by-name headers ".dynamic"))
           (name (lambda (offset)
                   (nelisp-elf--cstring-at bytes (+ (plist-get dynstr :offset) offset)
                                           (+ (plist-get dynstr :offset) (plist-get dynstr :size)))))
           soname names)
      (unless (and dynstr dynsym dynamic)
        (error "ELF shared library has no dynamic symbol sections: %s" file))
      (cl-loop for at from (plist-get dynamic :offset) by 16
               repeat (/ (plist-get dynamic :size) 16)
               when (= (nelisp-elf--read-le32 bytes at) 14)
               do (setq soname (funcall name (nelisp-elf--read-le32 bytes (+ at 8)))))
      (cl-loop for at from (plist-get dynsym :offset) by nelisp-elf--sym-size
               repeat (/ (plist-get dynsym :size) nelisp-elf--sym-size)
               unless (or (= (nelisp-elf--read-le16 bytes (+ at 6)) nelisp-elf--shn-undef)
                          (zerop (ash (aref bytes (+ at 4)) -4)))
               do (push (funcall name (nelisp-elf--read-le32 bytes at)) names))
      (cons soname (nreverse names)))))

(provide 'nelisp-elf-shared)
;;; nelisp-elf-shared.el ends here

;;; nelisp-runtime-library.el --- Private runtime product linking -*- lexical-binding: t; -*-

(require 'nelisp-library)
(require 'nelisp-runtime-library-resources)
(require 'nelisp-static-linker)

(defun nelisp-library-runtime-link-unit (units exports &optional imports)
  "Combine Linux runtime UNITS into one relocatable, private link unit.
EXPORTS are the only globally visible definitions.  IMPORTS lists the
external function names intentionally left undefined.  Preserve relocations
until the shared or static library linker chooses the final addresses."
  (let* ((combined (nelisp-link-combine-sections units 'x86_64))
         (layout '((text . 0) (rodata . 0) (data . 0) (bss . 0)))
         (symtab (nelisp-link--collect-defined-symbols units combined layout))
         symbols relocs)
    (dolist (name exports)
      (unless (gethash name symtab)
        (error "Runtime export is undefined: %s" name)))
    (maphash (lambda (name entry)
               (push (list :name name :value (plist-get entry :value)
                           :size (plist-get entry :size)
                           :section (plist-get entry :section)
                           :type (plist-get entry :type)
                           :bind (if (member name exports) 'global 'local))
                     symbols))
             symtab)
    (dolist (name imports)
      (when (gethash name symtab)
        (error "Runtime import is locally defined: %s" name))
      (push (list :name name :value 0 :section 'undef :bind 'global :type 'func)
            symbols))
    (dolist (unit units)
      (dolist (rel (plist-get unit :relocs))
        (let* ((section (nelisp-link--reloc-section rel))
               (name (nelisp-link--reloc-symbol-name rel))
               (offset (nelisp-link--combined-offset combined section
                                                     (plist-get unit :name))))
          (unless (or (gethash name symtab) (member name imports))
            (signal 'nelisp-link--unresolved-symbol (list name (plist-get unit :name))))
          (let ((type (plist-get rel :type))
                (addend (or (plist-get rel :addend) 0)))
            ;; Static link units measure x86 PC32/PLT32 from the end of
            ;; the field; ELF writers measure from its beginning.
            (when (memq type '(pc32 plt32)) (setq addend (- addend 4)))
            (push (list :section section :symbol name :type type
                        :offset (+ offset (plist-get rel :offset)) :addend addend)
                  relocs)))))
    (list :machine 'x86_64
          :rodata-alignment (when (gethash "nl_library_image" symtab) 4096)
          :text (plist-get (cdr (assq 'text combined)) :bytes)
          :rodata (plist-get (cdr (assq 'rodata combined)) :bytes)
          :data (plist-get (cdr (assq 'data combined)) :bytes)
          :bss-size (plist-get (cdr (assq 'bss combined)) :bytes)
          :symbols (sort symbols (lambda (a b) (string< (plist-get a :name)
                                                        (plist-get b :name))))
          :relocs (nreverse relocs))))

(defun nelisp-library-runtime--validate-product (product)
  "Validate PRODUCT as a C identifier."
  (unless (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" product)
    (error "Invalid runtime product C identifier: %s" product)))

(defun nelisp-library-runtime-abi-unit (product entries &optional format)
  "Compile PRODUCT's version 1 C ABI table and accessor.
ENTRIES is an alist mapping the ABI function slots to native symbol
names.  These symbols are supplied by the product's runtime units."
  (nelisp-library-runtime--validate-product product)
  (let* ((fields '(create call destroy make_integer make_float make_string
                          get_integer get_float get_string release last_error))
         (size (* 8 (1+ (length fields))))
         (bytes (cons size (make-list (1- size) 0)))
         (table (intern (concat product "_api_table")))
         (accessor (intern (concat product "_runtime")))
         (relocs
          (cl-loop for field in fields for offset from 8 by 8
                   for name = (alist-get field entries)
                   unless (and (stringp name) (not (string-empty-p name)))
                   do (error "Missing runtime ABI entry: %s" field)
                   collect (list offset (intern name) 0))))
    (nelisp-link-unit-from-aot
     "runtime-abi.o"
     (nelisp-aot-compile-to-link-unit
      `(seq (data-blob ,table ,bytes data ,relocs)
            (defun ,accessor (major api)
              (if (= api 0) 6
                (seq (ptr-write-u64 api 0 0)
                     (if (= (logand major 4294967295) 1)
                         (seq (ptr-write-u64 api 0 (data-addr ,table)) 0)
                       9)))))
      :arch 'x86_64 :format (or format 'elf)))))

(defun nelisp-library-runtime-header (product)
  "Return the version 1 runtime C interface header for PRODUCT."
  (nelisp-library-runtime--validate-product product)
  (let ((guard (concat "NL_RUNTIME_PRODUCT_" product "_H")))
    (format "#ifndef %s
#define %s
#include <stddef.h>
#include <stdint.h>

#ifndef NL_RUNTIME_ABI_H
#define NL_RUNTIME_ABI_H
#define NL_ABI_MAJOR 1

typedef struct nl_runtime nl_runtime;
typedef struct { uint64_t slot, generation; } nl_value;
typedef struct { const char *bytes; size_t size; } nl_text;

typedef enum {
    NL_OK = 0,
    NL_ERROR_SIGNAL,
    NL_ERROR_THROW,
    NL_ERROR_EXIT,
    NL_ERROR_BUSY,
    NL_ERROR_THREAD,
    NL_ERROR_ARGUMENT,
    NL_ERROR_MEMORY,
    NL_ERROR_IMAGE,
    NL_ERROR_VERSION
} nl_status;

typedef struct {
    size_t size;
    void (*log)(void *user, int level, nl_text message);
    void *user;
    uint64_t flags;
} nl_options;

#define NL_OPTION_VERIFY_IMAGE UINT64_C(1)

typedef struct {
    size_t size;
    nl_status (*create)(const nl_options *, nl_runtime **);
    nl_status (*call)(nl_runtime *, const char *, const nl_value *, size_t, nl_value *);
    nl_status (*destroy)(nl_runtime *);
    nl_status (*make_integer)(nl_runtime *, int64_t, nl_value *);
    nl_status (*make_float)(nl_runtime *, double, nl_value *);
    nl_status (*make_string)(nl_runtime *, nl_text, nl_value *);
    nl_status (*get_integer)(nl_runtime *, nl_value, int64_t *);
    nl_status (*get_float)(nl_runtime *, nl_value, double *);
    nl_status (*get_string)(nl_runtime *, nl_value, char *, size_t *);
    nl_status (*release)(nl_runtime *, nl_value);
    nl_status (*last_error)(nl_runtime *, char *, size_t *, nl_value *);
} nl_api;
#endif

#ifdef __cplusplus
extern \"C\" {
#endif
nl_status %s_runtime(uint32_t abi_major, const nl_api **api);
#ifdef __cplusplus
}
#endif
#endif
" guard guard product)))

(defun nelisp-library-runtime-write-linux (product version units directory &optional imports)
  "Package a prepared Linux runtime product from native UNITS in DIRECTORY.
UNITS must include PRODUCT_runtime, the ABI accessor.  VERSION is the
product's package version; SONAME uses the runtime ABI major.  IMPORTS is
an optional list of (SONAME FUNCTION...) groups for external functions.
Return the shared library path after staging the archive, header and
pkg-config file."
  (let* ((header-text (nelisp-library-runtime-header product))
         (accessor (concat product "_runtime"))
         (imports (nelisp-library--imports imports t))
         (import-names (mapcar #'car (car (nelisp-elf-shared--imports imports))))
         (unit (nelisp-library-runtime-link-unit units (list accessor) import-names))
         (shared (concat "lib" product ".so.1"))
         (link (concat "lib" product ".so"))
         (archive (concat "lib" product ".a"))
         (header (concat product ".h"))
         (pc (concat product ".pc"))
         (destination (expand-file-name directory)))
    (unless (string-match-p "\\`[0-9]+\\(?:\\.[0-9]+\\)*\\'" version)
      (error "Invalid runtime product version: %s" version))
    (nelisp-library-call-staged
     product destination
     (lambda ()
       (nelisp-library-write-bytes
        shared (nelisp-elf-shared-bytes
                unit :exports (list accessor) :imports imports :soname shared
                :version (concat (upcase product) "_1") :nodelete t) #o755)
       (nelisp-library-write-bytes
        archive (nelisp-library-elf-archive-bytes product unit) #o644)
       (with-temp-file header (insert header-text))
       (make-symbolic-link shared link)
       (with-temp-file pc
         (insert (nelisp-library-pkg-config-text
                  product version '("${pcfiledir}" "${prefix}" "${prefix}")
                  (concat "-L${libdir} -l" product)
                  (when imports
                    (mapconcat (lambda (group) (concat "-l:" (car group))) imports " ")))))
       (list shared link archive header pc)))
    (expand-file-name shared destination)))


;; Complete-runtime products use the ordinary executable's native capture,
;; but patch only the private library/collector copies of its units.
(defvar nelisp-standalone--build-digest-marker)
(declare-function nelisp-intern-layout "nelisp-intern-layout" (field))

(defun nelisp-library-runtime-application-source (files)
  "Read Lisp application FILES in order as one UTF-8 startup form."
  (unless files (error "No application source files"))
  (concat "(progn\n"
          (mapconcat #'nelisp-library-runtime--read-bytes files "\n")
          "\n)"))

(defun nelisp-library-runtime--product-forms
    (product image-size image-span app-size static-map exports static-end
             trailer-offset &optional collector-path)
  "Compile private runtime entry points and the precise static-field walk.
STATIC-MAP is sorted (old-address native-symbol symbol-offset) triples.
COLLECTOR-PATH enables the build-time executable's streaming walk."
  (let ((boot (intern (concat product "_boot")))
        (eval-name (intern (concat product "_eval")))
        (scan-name (intern (concat product "_scan")))
        (entry-names (cl-loop for fn in exports for i from 0 collect (cons fn (intern (format "nl_library_export_%d" i)))))
        (state (intern (concat product "_state"))))
      `(seq
        (data-blob ,state ,(make-list 56 0) bss)
        (defun ,boot (path)
          (seq
           (extern-call nl_arena_init)
           (if (< (extern-call nl_cold_load_arena path) 0) 8
             (let* ((base (heap-read-u64 (data-addr nl_arena_base) 0))
                    (_stack (ptr-write-u64 base 1000 (aot-current-sp)))
                    (_boot (ptr-write-u64 base 168 1))
                    (globals (extern-call nl_alloc_bytes_uncheck 32 8))
                    (frames (extern-call nl_alloc_bytes_uncheck 32 8))
                    (unbound (extern-call nl_alloc_bytes_uncheck 32 8))
                    (ctx (extern-call nl_alloc_bytes_uncheck 184 8))
                    (builtin-buf (extern-call nl_alloc_bytes_uncheck 8 1))
                    (builtin-sym (extern-call nl_alloc_bytes_uncheck 32 8))
                    (src (extern-call nl_alloc_bytes_uncheck 32 8))
                    (cursor (extern-call nl_alloc_bytes_uncheck 32 8))
                    (result (extern-call nl_alloc_bytes_uncheck 32 8))
                    (pool (extern-call nl_alloc_bytes_uncheck 1048576 8))
                    (out (extern-call nl_alloc_bytes_uncheck 32 8)))
               (seq
                (extern-call nl_bootstrap_make_mirror globals frames unbound)
                (extern-call nl_cold_overwrite_globals globals path)
                (extern-call nl_function_epoch_restore)
                (extern-call nl_symcells_attach globals)
                (extern-call nl_sym_unbound)
                (extern-call nl_static_syms_init)
                (ptr-write-u64 builtin-buf 0 31078196194145634)
                (extern-call nl_alloc_symbol builtin-buf 7 builtin-sym)
                (extern-call nl_frame_scratch_write_lexframe_sym (extern-call nl_frame_push_sym0_ptr))
                (extern-call nl_frame_scratch_write_hashsym (extern-call nl_frame_push_sym1_ptr))
                (extern-call nl_sexp_clone_into globals ctx)
                (extern-call nl_sexp_clone_into frames (+ ctx 32))
                (extern-call nl_sexp_clone_into unbound (+ ctx 64))
                (extern-call nl_sym_fwd_init ctx)
                (ptr-write-u64 ctx 176 0)
                (ptr-write-u64 ctx 96 0)
                (ptr-write-u64 ctx 104 1000)
                (ptr-write-u64 base 992 32768)
                (ptr-write-u64 base 1008 1)
                (ptr-write-u64 base 104 (+ (heap-read-u64 base 728) 16777216))
                (ptr-write-u64 base 152 0)
                (ptr-write-u64 base 192 1)
                (ptr-write-u64 base 224 1)
                (ptr-write-u64 base 208 (+ base (heap-read-u64 base 0)))
                (ptr-write-u64 base 168 0)
                (ptr-write-u64 (data-addr nl_gc_stats) 0 0)
                (ptr-write-u64 (data-addr nl_gc_stats) 8 0)
                (ptr-write-u64 (data-addr nl_gc_until_base) 0 0)
                (ptr-write-u64 (data-addr nl_gc_until) 0 0)
                (ptr-write-u64 (data-addr ,state) 0 ctx)
                (ptr-write-u64 (data-addr ,state) 8 builtin-sym)
                (ptr-write-u64 (data-addr ,state) 16 src)
                (ptr-write-u64 (data-addr ,state) 24 cursor)
                (ptr-write-u64 (data-addr ,state) 32 result)
                (ptr-write-u64 (data-addr ,state) 40 pool)
                (ptr-write-u64 (data-addr ,state) 48 out)
                0)))))
        (data-blob nl_library_static_map
                   ,(or (cl-loop for (old _symbol _offset) in static-map append
                                 (append (cl-loop for n from 0 below 8 collect (logand (ash old (- (* n 8))) 255))
                                         (make-list 8 0)))
                        (make-list 16 0)) data
                   ,(cl-loop for (_old symbol offset) in static-map for i from 0
                             collect (list (+ (* i 16) 8) symbol offset)))
        (data-blob nl_library_counts ,(make-list 24 0) bss)
        (defun ,scan-name (mode)
          (let* ((base (heap-read-u64 (data-addr nl_arena_base) 0))
                 (ctx (heap-read-u64 (data-addr ,state) 0))
                 (ds (+ base 1024)) (count (data-addr nl_library_counts)))
            (seq
             (ptr-write-u64 count 0 0) (ptr-write-u64 count 8 0)
             (extern-call nl_gc_index_prepare)
             (ptr-write-u64 (data-addr nl_gc_loop_ctx) 24 1)
             (extern-call nl_fa_recorded_env ctx ds ,image-span 0 count count mode)
             (extern-call nl_fa_roots ds ,image-span 0 count count mode)
             (ptr-write-u64 (data-addr nl_gc_loop_ctx) 24 0)
             (extern-call nl_gc_index_end)
             (extern-call nl_gc_mark_reset_all)
             (if (> (heap-read-u64 count 8) 0) -1 (heap-read-u64 count 0)))))
        (defun nl_library_replace_nl_fa_field_kind (waddr tgt ptag ds span dest cin cout dir)
          (if (and (>= tgt 4194304) (< tgt ,static-end)
                   (>= waddr ds) (< waddr (+ ds span)))
              (seq
               (ptr-write-u64 cin 0 (+ (heap-read-u64 cin 0) 1))
               (if (= dir 6)
                     (let ((field (- waddr ds)))
                       (seq
                        (ptr-write-u64 cin 16 field)
                        (if (/= (syscall-direct 1 1 (+ cin 16) 8 0 0 0) 8)
                            (ptr-write-u64 cout 8 1) 0)
                        (ptr-write-u64 cin 16 (+ tgt ptag))
                        (if (/= (syscall-direct 1 1 (+ cin 16) 8 0 0 0) 8)
                            (ptr-write-u64 cout 8 1) 0))) 0)
               0) 0))
        (defun ,eval-name (source length)
          (let* ((base (heap-read-u64 (data-addr nl_arena_base) 0))
                 (ctx (heap-read-u64 (data-addr ,state) 0))
                 (builtin-sym (heap-read-u64 (data-addr ,state) 8))
                 (src (heap-read-u64 (data-addr ,state) 16))
                 (cursor (heap-read-u64 (data-addr ,state) 24))
                 (result (heap-read-u64 (data-addr ,state) 32))
                 (pool (heap-read-u64 (data-addr ,state) 40))
                 (out (heap-read-u64 (data-addr ,state) 48)))
            (seq
             (ptr-write-u64 base 1000 (aot-current-sp))
             (ptr-write-u64 base 16 0)
             (extern-call nl_alloc_str source length src)
             (ptr-write-u64 cursor 0 2)
             (ptr-write-u64 cursor 8 0)
             (if (/= (extern-call nelisp_reader_parse_one src cursor result pool 0) 1) -10
               (seq (ptr-write-u64 out 0 0) (ptr-write-u64 out 8 0)
                    (if (/= (extern-call nl_driver_eval_with_recorded_roots result ctx out pool src cursor builtin-sym 0) 0)
                        1
                      0))))))
        ,@(when collector-path
            `((data-blob nl_library_collect_path ,(append (string-to-list (encode-coding-string collector-path (quote utf-8))) (list 0)) rodata)
              (defun nl_library_collect_main ()
                (if (/= (,boot (data-addr nl_library_collect_path)) 0) 8
                  (if (< (,scan-name 6) 0) 8 0)))))
        (data-blob nl_library_control ,(make-list 144 0) bss)
        (data-blob nl_library_jump ,(make-list 256 0) bss)
        (data-blob nl_library_handles ,(make-list 2048 0) bss)
        (data-blob nl_library_mappings ,(make-list 65536 0) bss)
        ;; Object handles: the values live in a Lisp vector, so the collector
        ;; sees and may move them; a handle holds only its index.
        (data-blob nl_library_objects_init ,(string-to-list "(defvar nelisp-library--objects (make-vector 64 nil))") rodata)
        ;; Writable copy made at create: a second initialized `data' blob beside
        ;; the static map makes the COFF unit crash at create.
        (data-blob nl_library_objects_clear_text ,(string-to-list "(aset nelisp-library--objects 00 nil)") rodata)
        (data-blob nl_library_objects_clear ,(make-list 40 0) bss)
        (data-blob nl_library_objects_name ,(string-to-list "nelisp-library--objects") rodata)
        (data-blob nl_library_aref (97 114 101 102) rodata)
        (data-blob nl_library_aset (97 115 101 116) rodata)
        (data-blob nl_library_owner (0 0 0 0 0 0 0 0) bss)
        ,@(nelisp-library-runtime-resources-forms)
        (data-blob nl_library_memfd_name (110 108 45 105 109 97 103 101 0) rodata)
        (data-blob nl_library_error_signal ,(append (string-to-list "Lisp signal") (list 0)) rodata)
        (data-blob nl_library_error_throw ,(append (string-to-list "no-catch") (list 0)) rodata)
        (data-blob nl_library_error_exit ,(append (string-to-list "Lisp exit") (list 0)) rodata)
        (data-blob nl_library_error_memory ,(append (string-to-list "Runtime memory exhausted") (list 0)) rodata)
        ,@(mapcar (lambda (entry) `(data-blob ,(cdr entry) ,(append (string-to-list (encode-coding-string (car entry) (quote utf-8))) (list 0)) rodata)) entry-names)
        (defun nl_library_track (base size)
          (if (< base 4096) 0
            (let ((i 0) (table (data-addr nl_library_mappings)))
              (seq
               (while (and (< i 4096) (/= (heap-read-u64 table (* i 16)) 0)) (setq i (+ i 1)))
               (if (= i 4096) (seq (syscall-direct 11 base size 0 0 0 0) 0)
                 (seq (ptr-write-u64 table (* i 16) base)
                      (ptr-write-u64 table (+ (* i 16) 8) size) base))))))
        (defun nl_library_replace_nl_os_alloc_chunk (size)
          (nl_library_track (syscall-direct 9 0 size 3 34 -1 0) size))
        (defun nl_library_replace_nl_os_alloc_fixed (addr size)
          (let ((p (syscall-direct 9 addr size 3 1048610 -1 0)))
            (if (< p 4096) 0
              (if (= p addr) (nl_library_track p size) (seq (syscall-direct 11 p size 0 0 0 0) 0)))))
        (defun nl_library_replace_nl_os_free_chunk (base size)
          (let ((i 0) (table (data-addr nl_library_mappings)))
            (seq
             (while (and (< i 4096) (/= (heap-read-u64 table (* i 16)) base)) (setq i (+ i 1)))
             (if (< i 4096) (ptr-write-u64 table (* i 16) 0) 0)
             (syscall-direct 11 base size 0 0 0 0))))
        (defun nl_library_replace_nl_intern_region_init ()
          (let* ((fixed (heap-read-u64 (data-addr nl_library_image) 80))
                 (p0 (nl_library_replace_nl_os_alloc_fixed fixed ,(nelisp-intern-layout :intern-bytes)))
                 (p (if (= p0 0) (nl_library_replace_nl_os_alloc_chunk ,(nelisp-intern-layout :intern-bytes)) p0))
                 (base (heap-read-u64 (data-addr nl_arena_base) 0)))
            (if (= p 0) (nl_library_replace_nl_os_alloc_fail)
              (seq (ptr-write-u64 base ,(nelisp-intern-layout :control-base) p)
                   (ptr-write-u64 base ,(nelisp-intern-layout :control-cursor) (+ p ,(nelisp-intern-layout :table-bytes))) p))))
        (defun nl_library_replace_nl_cold_move_intern () (nl_library_replace_nl_intern_region_init))
        (defun nl_library_replace_nl_os_alloc_fail ()
          (seq (nl_library_child_exit 88) (extern-call longjmp (data-addr nl_library_jump) 7) 0))
        (defun nl_library_replace_nl_os_exit_process (code)
          (seq (nl_library_child_exit code) (extern-call longjmp (data-addr nl_library_jump) 3) 0))
        (defun nl_library_replace_nl_cold_open (override)
          (let* ((fd (heap-read-u64 (data-addr nl_library_control) 40))
                 (seek (syscall-direct 8 fd (heap-read-u64 (data-addr nl_library_control) 96) 0 0 0 0)))
            (if (< seek 0) -1 (syscall-direct 32 fd 0 0 0 0 0))))
        (defun nl_library_replace_nl_boot_application_origin ()
          (heap-read-u64 (data-addr nl_library_control) 96))
        (defun nl_library_replace_nl_cold_extent (fd) ,image-size)
        (defun nl_library_replace_nl_cold_force_reloc_p () 0)
        (data-blob nl_library_proc_exe ,(append (string-to-list "/proc/self/exe") (list 0)) rodata)
        (data-blob nl_library_proc_maps ,(append (string-to-list "/proc/self/maps") (list 0)) rodata)
        (data-blob nl_library_read_mode (114 0) rodata)
        (data-blob nl_library_maps_format ,(append (string-to-list "%lx-%lx %*4s %lx %x:%x %lu") (list 0)) rodata)
        (defun nl_library_backing_matches (fd addr offset)
          (let ((buf (extern-call malloc 4352)) (ok 0))
            (if (= buf 0) 0
              (seq
               (if (and (= (syscall-direct 5 fd buf 0 0 0 0) 0)
                        (>= (heap-read-u64 buf 48) (+ offset ,image-size)))
                   (let ((maps (extern-call fopen (data-addr nl_library_proc_maps) (data-addr nl_library_read_mode)))
                         (line (+ buf 256))
                         (dev (heap-read-u64 buf 0))
                         (ino (heap-read-u64 buf 8)))
                     (if (= maps 0) 0
                       (seq
                        (while (and (= ok 0) (/= (extern-call fgets line 4096 maps) 0))
                          (if (= (extern-call sscanf line (data-addr nl_library_maps_format)
                                             (+ buf 144) (+ buf 152) (+ buf 160)
                                             (+ buf 168) (+ buf 172) (+ buf 176)) 6)
                              (let ((start (heap-read-u64 buf 144))
                                    (end (heap-read-u64 buf 152))
                                    (major (logand (heap-read-u64 buf 168) 4294967295))
                                    (minor (logand (sar (heap-read-u64 buf 168) 32) 4294967295)))
                                (if (and (>= addr start) (< addr end)
                                         (= (+ (heap-read-u64 buf 160) (- addr start)) offset)
                                         (= (heap-read-u64 buf 176) ino)
                                         (= major (logior (logand (sar dev 8) 4095) (logand (sar dev 32) 4294963200)))
                                         (= minor (logior (logand dev 255) (logand (sar dev 12) 4294967040))))
                                    (setq ok 1) 0)) 0))
                        (extern-call fclose maps)))) 0)
               (extern-call free buf)
               ok))))
        (defun nl_library_file_open ()
          (let* ((ctl (data-addr nl_library_control))
                 (addr (data-addr nl_library_image))
                 (info (+ ctl 104)))
            (if (= (extern-call dladdr addr info) 0) -1
              (let* ((base (heap-read-u64 info 8))
                     (ph (+ base (heap-read-u64 base 32)))
                     (path (if (= ph (extern-call getauxval 3))
                               (data-addr nl_library_proc_exe)
                             (heap-read-u64 info 0)))
                     (fd (syscall-direct 2 path 0 0 0 0 0))
                     (count (logand (heap-read-u64 base 56) 65535))
                     (offset -1))
                (seq
                 (while (> count 0)
                   (let ((vaddr (+ (if (= (logand (heap-read-u64 base 16) 65535) 2) 0 base) (heap-read-u64 ph 16))))
                     (seq
                      (if (and (= (logand (heap-read-u64 ph 0) 4294967295) 1)
                               (>= addr vaddr)
                               (<= (+ addr ,image-size) (+ vaddr (heap-read-u64 ph 32))))
                          (setq offset (+ (heap-read-u64 ph 8) (- addr vaddr))) 0)
                      (setq ph (+ ph 56))
                      (setq count (- count 1)))))
                 (if (or (< fd 0) (< offset 0) (/= (logand offset 4095) 0)
                         (= (nl_library_backing_matches fd addr offset) 0))
                     (seq (if (>= fd 0) (syscall-direct 3 fd 0 0 0 0 0) 0) -1)
                   (seq (ptr-write-u64 ctl 96 offset)
                        (ptr-write-u64 (data-addr nl_float_state) 112 offset)
                        (ptr-write-u64 (data-addr nl_float_state) 120 ,image-size)
                        fd)))))))
        (defun nl_library_embed_open ()
          (let ((fd (nl_library_file_open)))
            (if (>= fd 0) fd (nl_library_memfd_open))))
        (defun nl_library_memfd_open ()
          (let ((fd (syscall-direct 319 (data-addr nl_library_memfd_name) 1 0 0 0 0)) (off 0) (n 0))
            (if (< fd 0) -1
              (seq
               (while (< off ,image-size)
                 (seq (setq n (syscall-direct 1 fd (+ (data-addr nl_library_image) off) (- ,image-size off) 0 0 0))
                      (if (<= n 0) (setq off (+ ,image-size 1)) (setq off (+ off n)))))
               (if (/= off ,image-size) (seq (syscall-direct 3 fd 0 0 0 0 0) -1) fd)))))
        (defun nl_library_log (level bytes size)
          (let ((ctl (data-addr nl_library_control)))
            (seq (if (= (heap-read-u64 ctl 56) 0) 0
                     (call-ptr (heap-read-u64 ctl 56) (heap-read-u64 ctl 64) level bytes size)) size)))
        (defun nl_library_replace_nl_os_write_stdout (bytes size) (nl_library_log 0 bytes size))
        (defun nl_library_replace_nl_os_write_stderr (bytes size) (nl_library_log 1 bytes size))
        ;; The cold loader's diagnostics use direct syscalls in the executable.
        ;; The library reports them through its own log callback.
        (data-blob nl_library_bad_header ,(string-to-list "Invalid cold image header") rodata)
        (data-blob nl_library_bad_reloc ,(string-to-list "Invalid cold image relocations") rodata)
        (data-blob nl_library_bad_intern ,(string-to-list "Invalid cold image intern table") rodata)
        (data-blob nl_library_bad_digest ,(string-to-list "Cold image digest does not match runtime") rodata)
        (defun nl_library_replace_nl_cold_diag_bad_header ()
          (nl_library_log 1 (data-addr nl_library_bad_header) 25))
        (defun nl_library_replace_nl_cold_diag_bad_reloc ()
          (nl_library_log 1 (data-addr nl_library_bad_reloc) 30))
        (defun nl_library_replace_nl_cold_diag_bad_intern ()
          (nl_library_log 1 (data-addr nl_library_bad_intern) 31))
        (defun nl_library_replace_nl_cold_diag_bad_digest ()
          (nl_library_log 1 (data-addr nl_library_bad_digest) 40))
        (defun nl_library_clear_error ()
          (let ((ctl (data-addr nl_library_control)))
            (seq (if (= (heap-read-u64 ctl 72) 0) 0 (extern-call free (heap-read-u64 ctl 72)))
                 (ptr-write-u64 ctl 72 0) (ptr-write-u64 ctl 80 0) (ptr-write-u64 ctl 32 0) 0)))
        (defun nl_library_save_signal ()
          (let* ((ctl (data-addr nl_library_control)) (tag (extern-call nl_exit_tag_w))
                 (val (extern-call nl_exit_val_w)) (slot (heap-read-u64 (data-addr ,state) 48))
                 (name 0) (n 0) (message 0) (m 0) (p 0) (status 1))
            (seq
             (if (= (extern-call nl_val_tag tag) 4)
                 (seq (extern-call nl_sexp_clone_into tag slot)
                      (setq name (heap-read-u64 slot 16)) (setq n (heap-read-u64 slot 24))
                      (if (and (= n 8) (= (heap-read-u64 name 0) 7521983764263432046)) (setq status 2) 0)
                      (if (and (= n 11) (= (heap-read-u64 name 0) 7362674498223301997) (= (heap-read-u8 name 8) 117)
                               (= (heap-read-u8 name 9) 108) (= (heap-read-u8 name 10) 108))
                          (setq status 7) 0)) 0)
             (if (= (extern-call nl_val_tag val) 7)
                 (let ((first (extern-call nl_cons_car_word val)))
                   (if (or (= (extern-call nl_val_tag first) 5) (= (extern-call nl_val_tag first) 14))
                       (seq (extern-call nl_sexp_clone_into first slot)
                            (setq message (heap-read-u64 slot 16)) (setq m (heap-read-u64 slot 24))) 0)) 0)
             (if (> n 0)
                 (seq (setq p (extern-call malloc (+ n (if (> m 0) (+ m 2) 0))))
                      (if (= p 0) 0
                        (seq (extern-call memcpy p name n)
                             (if (> m 0) (seq (ptr-write-u8 p n 58) (ptr-write-u8 p (+ n 1) 32)
                                              (extern-call memcpy (+ p (+ n 2)) message m)) 0)
                             (ptr-write-u64 ctl 72 p) (ptr-write-u64 ctl 80 (+ n (if (> m 0) (+ m 2) 0)))))) 0)
             status)))
        (defun nl_library_reset ()
          (let ((i 0) (table (data-addr nl_library_mappings)) (ctl (data-addr nl_library_control)))
            (seq
             (nl_library_clear_error)
             (nl_library_release_os)
             (if (>= (heap-read-u64 ctl 40) 0) (syscall-direct 3 (heap-read-u64 ctl 40) 0 0 0 0 0) 0)
             (while (< i 4096)
               (let ((p (heap-read-u64 table (* i 16))))
                 (seq (if (= p 0) 0 (syscall-direct 11 p (heap-read-u64 table (+ (* i 16) 8)) 0 0 0 0))
                      (ptr-write-u64 table (* i 16) 0)
                      (setq i (+ i 1)))))
             (extern-call memset (data-addr nl_library_bss_start) 0 (- (data-addr nl_library_bss_end) (data-addr nl_library_bss_start)))
             (extern-call memset (data-addr ,state) 0 56)
             (ptr-write-u64 ctl 8 0) (ptr-write-u64 ctl 16 0)
             (ptr-write-u64 ctl 24 0) (ptr-write-u64 ctl 40 -1)
             (ptr-write-u64 ctl 136 0) (ptr-write-u64 ctl 96 0) (ptr-write-u64 ctl 56 0) (ptr-write-u64 ctl 64 0) (ptr-write-u64 ctl 0 0) 0)))
        (defun nl_library_create_start (out)
          (let ((ctl (data-addr nl_library_control)))
            (if (= (extern-call nl_cold_trailer_valid_p
                                (+ (data-addr nl_library_image) ,trailer-offset) 48) 0)
                (seq (nl_library_replace_nl_cold_diag_bad_digest) (nl_library_reset) 8)
              (let ((rc (extern-call _setjmp (data-addr nl_library_jump))))
                (if (/= rc 0) (seq (nl_library_reset) rc)
                  (let ((fd (nl_library_embed_open)))
                    (if (< fd 0) (seq (nl_library_reset) 7)
                      (seq
                       (ptr-write-u64 ctl 40 fd)
                       (if (/= (,boot 1) 0)
                           (seq (nl_library_reset) 8)
                         (seq
                          (let ((ds (+ (heap-read-u64 (data-addr nl_arena_base) 0) 1024)) (i 0))
                            (while (< i ,(length static-map))
                              (seq (ptr-write-u64 ds (heap-read-u64 (data-addr nl_library_static_map) (* i 16))
                                                   (heap-read-u64 (data-addr nl_library_static_map) (+ (* i 16) 8)))
                                   (setq i (+ i 1)))))
                          (syscall-direct 3 fd 0 0 0 0 0) (ptr-write-u64 ctl 40 -1)
                          (extern-call memcpy (data-addr nl_library_objects_clear) (data-addr nl_library_objects_clear_text) 37)

                          (if (and (/= (logand (heap-read-u64 ctl 136) 1) 0)
                                   (/= (,scan-name 5) 0))
                              (seq (nl_library_reset) 8)
                            (if (/= (if (/= (,eval-name (data-addr nl_library_app) ,app-size) 0) 1 (,eval-name (data-addr nl_library_objects_init) 53)) 0)
                              (seq (nl_library_reset) 1)
                            (seq (ptr-write-u64 ctl 8 0)
                                 (ptr-write-u64 out 0 ctl) 0)))))))))))))
        (defun nl_library_create (options out)
          (let ((ctl (data-addr nl_library_control)))
            (if (= out 0) 6
              (seq (ptr-write-u64 out 0 0)
                   (if (and (/= options 0) (< (heap-read-u64 options 0) 24)) 6
                     (if (/= (atomic-compare-exchange ctl 0 (syscall-direct 186 0 0 0 0 0 0)) 1) 4
                       (seq
                        (if (= options 0) 0
                          (seq (ptr-write-u64 ctl 56 (heap-read-u64 options 8))
                               (ptr-write-u64 ctl 64 (heap-read-u64 options 16))
                               (if (>= (heap-read-u64 options 0) 32)
                                   (ptr-write-u64 ctl 136 (heap-read-u64 options 24)) 0)))
                        (ptr-write-u64 (data-addr nl_library_owner) 0 (syscall-direct 39 0 0 0 0 0 0))
                        (ptr-write-u64 ctl 8 1) (ptr-write-u64 ctl 40 -1)
                        (nl_library_create_start out))))))))
        (defun nl_library_check (rt)
          (let ((ctl (data-addr nl_library_control)))
            (if (or (/= rt ctl) (= (heap-read-u64 ctl 0) 0)) 6
              (if (/= (heap-read-u64 ctl 0) (syscall-direct 186 0 0 0 0 0 0)) 5
                (if (/= (heap-read-u64 ctl 8) 0) 4 0)))))
        (defun nl_library_destroy (rt)
          (let ((rc (nl_library_check rt)))
            (if (/= rc 0) rc
              (if (/= (heap-read-u64 rt 16) 0) 4 (nl_library_reset)))))
        (defun nl_library_new_handle (kind value size out)
          (let ((i 0) (table (data-addr nl_library_handles)) (ctl (data-addr nl_library_control)))
            (seq
             (while (and (< i 64) (/= (heap-read-u64 table (* i 32)) 0)) (setq i (+ i 1)))
             (if (= i 64) (seq (if (= kind 2) (extern-call free value) 0) 7)
               (let ((h (+ table (* i 32))) (gen (+ (heap-read-u64 ctl 48) 1)))
                 (seq (ptr-write-u64 ctl 48 gen) (ptr-write-u64 ctl 16 (+ (heap-read-u64 ctl 16) 1))
                      (ptr-write-u64 h 0 gen) (ptr-write-u64 h 8 kind)
                      (ptr-write-u64 h 16 value) (ptr-write-u64 h 24 size)
                      (ptr-write-u64 out 0 h) (ptr-write-u64 out 8 gen) 0))))))
        (defun nl_library_get_handle (slot gen)
          (let ((table (data-addr nl_library_handles)))
            (if (or (< slot table) (>= slot (+ table 2048)) (/= (logand (- slot table) 31) 0) (= gen 0)) 0
              (if (= (heap-read-u64 slot 0) gen) slot 0))))
        (defun nl_library_make_integer (rt value out)
          (let ((rc (nl_library_check rt)))
            (if (/= rc 0) rc (if (= out 0) 6 (nl_library_new_handle 1 value 0 out)))))
        (defun nl_library_utf8 (bytes n)
          (let ((i 0) (good 1) (c 0) (k 0) (b 0) (first 0))
            (seq
             (while (and (= good 1) (< i n))
               (seq (setq c (heap-read-u8 bytes i)) (setq i (+ i 1))
                    (setq k (cond ((< c 128) 0) ((and (>= c 194) (<= c 223)) 1)
                                  ((and (>= c 224) (<= c 239)) 2) ((and (>= c 240) (<= c 244)) 3) (t -1)))
                    (if (or (< k 0) (> (+ i k) n)) (setq good 0)
                      (seq (setq first 1)
                           (while (and (= good 1) (> k 0))
                             (seq (setq b (heap-read-u8 bytes i)) (setq i (+ i 1)) (setq k (- k 1))
                                  (if (or (< b 128) (> b 191)
                                          (and (= first 1) (or (and (= c 224) (< b 160)) (and (= c 237) (> b 159))
                                                               (and (= c 240) (< b 144)) (and (= c 244) (> b 143)))))
                                      (setq good 0) 0)
                                  (setq first 0)))))))
             good)))
        (defun nl_library_copy_string (bytes size out)
          (let ((p (extern-call malloc (if (= size 0) 1 size))))
            (if (= p 0) 7
              (seq (if (> size 0) (extern-call memcpy p bytes size) 0)
                   (nl_library_new_handle 2 p size out)))))
        (defun nl_library_make_string (rt bytes size out)
          (let ((rc (nl_library_check rt)))
            (if (/= rc 0) rc
              (if (or (= out 0) (< size 0) (and (= bytes 0) (> size 0))) 6
                (if (= (nl_library_utf8 bytes size) 0) 6 (nl_library_copy_string bytes size out))))))
        (defun nl_library_get_integer (rt slot gen out)
          (let ((rc (nl_library_check rt)))
            (if (/= rc 0) rc
              (let ((h (nl_library_get_handle slot gen)))
              (if (or (= h 0) (= out 0)) 6
                (if (/= (heap-read-u64 h 8) 1) 6 (seq (ptr-write-u64 out 0 (heap-read-u64 h 16)) 0)))))))
        (defun nl_library_get_string (rt slot gen buffer sizeptr)
          (let ((rc (nl_library_check rt)))
            (if (/= rc 0) rc
              (let ((h (nl_library_get_handle slot gen)))
              (if (or (= h 0) (= sizeptr 0)) 6
                (if (/= (heap-read-u64 h 8) 2) 6
                  (let ((size (heap-read-u64 h 24)) (cap (heap-read-u64 sizeptr 0)))
                    (seq (ptr-write-u64 sizeptr 0 size)
                         (if (= buffer 0) 0
                           (if (< cap size) 6 (seq (extern-call memcpy buffer (heap-read-u64 h 16) size) 0)))))))))))
        (defun nl_library_release (rt slot gen)
          (let ((rc (nl_library_check rt)))
            (if (/= rc 0) rc
              (let ((h (nl_library_get_handle slot gen)))
              (if (= h 0) 6
                (seq (if (= (heap-read-u64 h 8) 2) (extern-call free (heap-read-u64 h 16)) 0)
                     (if (and (= (heap-read-u64 h 8) 4) (= (heap-read-u64 rt 24) 0))
                         (seq (ptr-write-u64 rt 8 1)
                              (let ((jump (extern-call _setjmp (data-addr nl_library_jump))))
                                (if (= jump 0) (nl_library_clear_object (heap-read-u64 h 16))
                                  (ptr-write-u64 rt 24 jump)))
                              (ptr-write-u64 rt 8 0))
                       0)
                     (ptr-write-u64 h 0 0) (ptr-write-u64 rt 16 (- (heap-read-u64 rt 16) 1)) 0))))))

        (defun nl_library_make_float_bits (rt bits out)
          (let ((rc (nl_library_check rt)))
            (if (/= rc 0) rc (if (= out 0) 6 (nl_library_new_handle 3 bits 0 out)))))
        (defun nl_library_get_float (rt slot gen out)
          (let ((rc (nl_library_check rt)))
            (if (/= rc 0) rc
              (let ((h (nl_library_get_handle slot gen)))
                (if (or (= h 0) (= out 0)) 6
                  (if (/= (heap-read-u64 h 8) 3) 6 (seq (ptr-write-u64 out 0 (heap-read-u64 h 16)) 0)))))))
        (defun nl_library_last_error (rt buffer sizeptr data)
          (let ((rc (nl_library_check rt)))
            (if (/= rc 0) rc
              (if (= sizeptr 0) 6
                (let* ((status (heap-read-u64 rt 32))
                       (str (cond ((/= (heap-read-u64 rt 72) 0) (heap-read-u64 rt 72)) ((= status 2) (data-addr nl_library_error_throw)) ((= status 3) (data-addr nl_library_error_exit)) ((= status 7) (data-addr nl_library_error_memory)) (t (data-addr nl_library_error_signal))))
                       (n (if (/= (heap-read-u64 rt 72) 0) (heap-read-u64 rt 80) (if (= status 0) 0 (extern-call strlen str)))) (cap (heap-read-u64 sizeptr 0)))
                  (seq (if (= data 0) 0 (seq (ptr-write-u64 data 0 0) (ptr-write-u64 data 8 0)))
                       (ptr-write-u64 sizeptr 0 n)
                       (if (= buffer 0) 0 (if (< cap n) 6 (seq (extern-call memcpy buffer str n) 0)))))))))
        (defun nl_library_export_p (name)
          (if (= name 0) 0
            (if (or ,@(mapcar (lambda (entry) `(= (extern-call strcmp name (data-addr ,(cdr entry))) 0)) entry-names)) 1 0)))
        (defun nl_library_free_slot ()
          (let ((i 0) (table (data-addr nl_library_handles)))
            (seq (while (and (< i 64) (/= (heap-read-u64 table (* i 32)) 0)) (setq i (+ i 1))) i)))
        (defun nl_library_clear_object (index)
          (seq (ptr-write-u8 (data-addr nl_library_objects_clear) 30 (+ 48 (/ index 10)))
               (ptr-write-u8 (data-addr nl_library_objects_clear) 31 (+ 48 (- index (* 10 (/ index 10)))))
               (,eval-name (data-addr nl_library_objects_clear) 37)))
        (defun nl_library_cons (car cdr)
          (let ((cell (extern-call nl_alloc_consbox)))
            (seq (ptr-write-u64 cell 0 car) (ptr-write-u64 cell 8 cdr) (+ cell 2))))
        (defun nl_library_symbol (bytes size)
          (let ((sym (extern-call nl_alloc_bytes_uncheck 32 8)))
            (seq (extern-call nl_alloc_symbol bytes size sym) sym)))
        ;; The form (aref nelisp-library--objects INDEX).
        (defun nl_library_object_form (index)
          (nl_library_cons
           (nl_library_symbol (data-addr nl_library_aref) 4)
           (nl_library_cons
            (nl_library_symbol (data-addr nl_library_objects_name) 23)
            (nl_library_cons (extern-call wf_write_int_w 0 index) 3))))
        ;; The form (aset nelisp-library--objects INDEX FORM).
        (defun nl_library_store_form (index form)
          (nl_library_cons
           (nl_library_symbol (data-addr nl_library_aset) 4)
           (nl_library_cons
            (nl_library_symbol (data-addr nl_library_objects_name) 23)
            (nl_library_cons (extern-call wf_write_int_w 0 index)
                             (nl_library_cons form 3)))))
        (defun nl_library_call_inner (name args count out)
          (let* ((base (heap-read-u64 (data-addr nl_arena_base) 0))
                 (ctx (heap-read-u64 (data-addr ,state) 0))
                 (bsym (heap-read-u64 (data-addr ,state) 8))
                 (src (heap-read-u64 (data-addr ,state) 16))
                 (cursor (heap-read-u64 (data-addr ,state) 24))
                 (result (heap-read-u64 (data-addr ,state) 32))
                 (pool (heap-read-u64 (data-addr ,state) 40))
                 (value (heap-read-u64 (data-addr ,state) 48))
                 (i count) (form 3) (arg 0) (h 0) (cell 0) (kind 0) (status 0)
                 (vslot (nl_library_free_slot)))
            (seq
             (ptr-write-u64 base 1000 (aot-current-sp)) (ptr-write-u64 base 16 0)
             (while (and (> i 0) (= status 0))
               (seq (setq i (- i 1))
                    (setq h (nl_library_get_handle (heap-read-u64 args (* i 16)) (heap-read-u64 args (+ (* i 16) 8))))
                    (if (= h 0) (setq status 6)
                      (seq (setq kind (heap-read-u64 h 8))
                           (setq arg (cond ((= kind 1) (extern-call wf_write_int_w 0 (heap-read-u64 h 16)))
                                            ((= kind 2) (extern-call nl_alloc_str_w (heap-read-u64 h 16) (heap-read-u64 h 24) 0))
                                            ((= kind 4) (nl_library_object_form (heap-read-u64 h 16)))
                                            (t (let ((v (extern-call nl_alloc_bytes_uncheck 32 8)))
                                                 (seq (ptr-write-u64 v 0 3) (ptr-write-u64 v 8 (heap-read-u64 h 16)) v)))))
                           (setq cell (extern-call nl_alloc_consbox))
                           (ptr-write-u64 cell 0 arg) (ptr-write-u64 cell 8 form) (setq form (+ cell 2))))))
             (if (= vslot 64) (setq status 7) 0)
             (if (/= status 0) status
               (let ((sym (extern-call nl_alloc_bytes_uncheck 32 8)))
                 (seq
                  (extern-call nl_alloc_symbol name (extern-call strlen name) sym)
                  (setq cell (extern-call nl_alloc_consbox))
                  (ptr-write-u64 cell 0 sym) (ptr-write-u64 cell 8 form)
                  (extern-call nl_sexp_clone_into (nl_library_store_form vslot (+ cell 2)) result)
                  (ptr-write-u64 value 0 0) (ptr-write-u64 value 8 0)
                  (if (/= (extern-call nl_driver_eval_with_recorded_roots result ctx value pool src cursor bsym 0) 0) (nl_library_save_signal)
                    (let* ((tag (heap-read-u8 value 0))
                           (rc (cond ((= tag 2) (nl_library_new_handle 1 (heap-read-u64 value 8) 0 out))
                                     ((= tag 3) (nl_library_new_handle 3 (heap-read-u64 value 8) 0 out))
                                     ((or (= tag 5) (= tag 14)) (nl_library_copy_string (heap-read-u64 value 16) (heap-read-u64 value 24) out))
                                     (t (nl_library_new_handle 4 vslot 0 out)))))
                      ;; A scalar was copied, so the vector need not keep it.
                      (seq (if (or (= tag 2) (= tag 3) (= tag 5) (= tag 14))
                               (nl_library_clear_object vslot) 0)
                           rc)))))))))
        (defun nl_library_call (rt name args count out)
          (let ((rc (nl_library_check rt)))
            (if (/= rc 0) rc
              (if (/= (heap-read-u64 rt 24) 0) (heap-read-u64 rt 24)
                (if (or (= out 0) (< count 0) (> count 64) (and (> count 0) (= args 0)) (= (nl_library_export_p name) 0)) 6
                  (seq (ptr-write-u64 out 0 0) (ptr-write-u64 out 8 0)
                       (ptr-write-u64 rt 8 1)
                       (nl_library_clear_error)
                       (let ((jump (extern-call _setjmp (data-addr nl_library_jump))))
                         (seq (setq rc (if (= jump 0) (nl_library_call_inner name args count out) jump))
                              (if (/= jump 0) (ptr-write-u64 rt 24 jump) 0)
                              (ptr-write-u64 rt 32 rc) (ptr-write-u64 rt 8 0) rc))))))))
        )))

(defun nelisp-library-runtime--product-code-unit (&rest args)
  "Compile the Linux private entry points; ARGS are those of the forms."
  (nelisp-link-unit-from-aot
   "runtime-product.o"
   (nelisp-aot-compile-to-link-unit
    (apply #'nelisp-library-runtime--product-forms args)
    :arch 'x86_64 :format 'elf)))

(defun nelisp-library-runtime--read-bytes (file)
  (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally file) (buffer-string)))
(defun nelisp-library-runtime--u64 (bytes offset)
  (cl-loop for i from 0 below 8 sum (ash (aref bytes (+ offset i)) (* i 8))))
(defun nelisp-library-runtime--read-uint (bytes offset width)
  (cl-loop for i from 0 below width sum (ash (aref bytes (+ offset i)) (* 8 i))))
(defun nelisp-library-runtime--image-trailer-offset (image digest &optional version)
  "Find the verified digest trailer of IMAGE.
VERSION is the trailer version: 6 for the Linux mapped image, the default,
and 4 for the others."
  (let ((start 0) match trailers)
    (while (setq match (string-search digest image start))
      (when (and (>= match 16)
                 (= (nelisp-library-runtime--u64 image (- match 16)) 1195655758)
                 (= (nelisp-library-runtime--u64 image (- match 8)) (or version 6)))
        (push (- match 16) trailers))
      (setq start (1+ match)))
    (unless (= (length trailers) 1)
      (error "Image digest does not match the executable's trailer"))
    (car trailers)))

(defun nelisp-library-runtime--symbol-map (bytes)
  "Read the ELF64 little-endian executable symbol table."
  (unless (and (equal (substring bytes 0 6) (unibyte-string 127 69 76 70 2 1))
               (= (nelisp-library-runtime--read-uint bytes 16 2) 2))
    (error "Expected a matching ELF64 executable"))
  (let ((shoff (nelisp-library-runtime--u64 bytes 40)) (size (nelisp-library-runtime--read-uint bytes 58 2))
        (count (nelisp-library-runtime--read-uint bytes 60 2)) symbols)
    (unless (and (= size 64) (> count 0) (<= (+ shoff (* count size)) (length bytes)))
      (error "Invalid ELF section table"))
    (dotimes (i count)
      (let ((sh (+ shoff (* i size))))
        (when (= (nelisp-library-runtime--read-uint bytes (+ sh 4) 4) 2)
          (let* ((off (nelisp-library-runtime--u64 bytes (+ sh 24))) (len (nelisp-library-runtime--u64 bytes (+ sh 32)))
                 (link (nelisp-library-runtime--read-uint bytes (+ sh 40) 4))
                 (str-section (+ shoff (* link size)))
                 (str-off (nelisp-library-runtime--u64 bytes (+ str-section 24)))
                 (str-len (nelisp-library-runtime--u64 bytes (+ str-section 32))))
            (unless (and (< link count) (= (nelisp-library-runtime--u64 bytes (+ sh 56)) 24)
                         (= (% len 24) 0) (<= (+ off len) (length bytes))
                         (<= (+ str-off str-len) (length bytes)))
              (error "Invalid ELF symbol table"))
            (cl-loop for entry from off below (+ off len) by 24 do
                     (let* ((name-index (nelisp-library-runtime--read-uint bytes entry 4))
                            (addr (nelisp-library-runtime--u64 bytes (+ entry 8)))
                            (ndx (nelisp-library-runtime--read-uint bytes (+ entry 6) 2)))
                       (when (and (> name-index 0) (< name-index str-len) (> ndx 0) (< ndx count) (> addr 0))
                         (let* ((begin (+ str-off name-index)) (end (string-search (unibyte-string 0) bytes begin)))
                           (unless (and end (< end (+ str-off str-len))) (error "Unterminated ELF symbol"))
                           (push (cons addr (substring bytes begin end)) symbols)))))))))
    (unless symbols (error "Executable has no symbol table"))
    (sort symbols (lambda (a b) (< (car a) (car b))))))
(defun nelisp-library-runtime--resolve-map (targets symbols units)
  (let ((sizes (make-hash-table :test (quote equal))))
    (dolist (u units)
      (dolist (s (plist-get u :symbols))
        (puthash (plist-get s :name) (or (plist-get s :size) 0) sizes)))
    (cl-loop for (field old tag) in (sort (delete-dups targets) (lambda (a b) (< (car a) (car b)))) collect
             (let ((best nil))
               (dolist (s symbols)
                 (when (and (<= (car s) old)
                            (gethash (cdr s) sizes)
                            (or (= (car s) old) (< (- old (car s)) (gethash (cdr s) sizes)))
                            (or (null best) (> (car s) (car best))))
                   (setq best s)))
               (unless best (error "Unresolved static image target 0x%x" old))
               (list field (intern (cdr best)) (+ (- old (car best)) tag))))))
(defun nelisp-library-runtime--replace-units (units names marker digest)
  "Copy UNITS, redirect private functions to library entries, and stamp DIGEST.
A five-byte PC-relative jump preserves internal calls in multi-function units.
The executable's capture is never modified."
  (let ((seen (make-hash-table :test (quote equal))) (stamp-count 0)
        (units (copy-tree units)))
    (dolist (u units)
      (dolist (sym (plist-get u :symbols))
        (let ((name (plist-get sym :name)))
          (when (member name names)
            (when (gethash name seen) (error "Duplicate replacement %s" name))
            (puthash name t seen)
            (let* ((off (plist-get sym :value))
                   (section (assq (quote text) (plist-get u :sections)))
                   (text (copy-sequence (cdr section))))
              (setcdr section text)
              (unless (and (eq (plist-get sym :section) (quote text)) (<= (+ off 5) (length text)))
                (error "Cannot replace %s" name))
              (dolist (r (plist-get u :relocs))
                (when (and (or (null (plist-get r :section)) (eq (plist-get r :section) (quote text)))
                           (>= (plist-get r :offset) off) (< (plist-get r :offset) (+ off 5)))
                  (error "Replacement overlaps relocation %s" name)))
              (aset text off #xe9)
              (dotimes (i 4) (aset text (+ off 1 i) 0))
              (plist-put u :relocs (cons (list :offset (+ off 1) :type (quote pc32) :symbol (concat "nl_library_replace_" name) :addend 0 :section (quote text)) (plist-get u :relocs)))))))
      (dolist (section (plist-get u :sections))
        (when (stringp (cdr section))
          (let* ((data (cdr section)) (pos (string-search marker data)))
            (when pos
              (let ((offset (+ pos (length marker))))
                (unless (equal (substring data offset (+ offset 32)) (make-string 32 0)) (error "Digest field not empty"))
                (setcdr section (concat (substring data 0 offset) digest (substring data (+ offset 32))))
                (cl-incf stamp-count)))))))
    (unless (= stamp-count 1) (error "Digest stamp count %d" stamp-count))
    (dolist (name names) (unless (gethash name seen) (error "Missing replacement %s" name)))
    units))
(defun nelisp-library-runtime--data-unit (symbol bytes section)
  (let ((n (if (eq section (quote bss)) bytes (length bytes))))
    (list :name (concat symbol ".o") :sections (list (cons section bytes))
          :symbols (list (list :name symbol :value 0 :section section :size n :bind (quote global) :type (quote object))) :relocs nil)))

(defun nelisp-library-runtime--entry-unit (name target bytes offset)
  (list :name (concat name ".o") :sections (list (cons (quote text) (apply (function unibyte-string) bytes)))
        :symbols (list (list :name name :value 0 :size (length bytes) :section (quote text) :bind (quote global) :type (quote func)))
        :relocs (list (list :offset offset :type (quote pc32) :symbol target :addend 0 :section (quote text)))))
(defun nelisp-library-runtime--collect-targets (units imports stock-symbols image-path image-bytes marker digest directory)
  (let* ((end (+ 8 (or (car (rassoc "nl_empty_vector" stock-symbols)) (error "Missing static range boundary"))))
         (helper (expand-file-name "collector" directory))
         (stderr-file (expand-file-name "collector.stderr" directory))
         (prepared (nelisp-library-runtime--replace-units
                    (nelisp-library-runtime-resources-wrap-units units)
                    (list "nl_fa_field_kind") marker digest))
         (code (nelisp-library-runtime--product-code-unit "collector" 0 (nelisp-library-runtime--u64 image-bytes 8) 0
                                                          (list (list 0 (quote nl_empty_vector) 0)) (list "unused") end 0 (expand-file-name image-path)))
         (entry (nelisp-library-runtime--entry-unit "nl_library_collect_start" "nl_library_collect_main"
                                                    (list #x48 #x83 #xe4 #xf0 #xe8 0 0 0 0 #x89 #xc7 #xb8 #x3c 0 0 0 #x0f #x05 #x0f #x0b) 5))
         (all (append (list (nelisp-library-runtime--data-unit "nl_library_bss_start" 8 (quote bss))) prepared
                      (list (nelisp-library-runtime--data-unit "nl_library_bss_end" 8 (quote bss)) code entry
                            (nelisp-library-runtime--data-unit "nl_library_image" (unibyte-string 0) (quote rodata))
                            (nelisp-library-runtime--data-unit "nl_library_app" (unibyte-string 0) (quote rodata))))))
    ;; The helper has a different import table and entry point.  Hot layout
    ;; residues belong to the stock executable, whose digest was verified.
    (dolist (unit prepared)
      (when (plist-member unit :layout-residue)
        (plist-put unit :layout-residue nil)))
    (nelisp-link-units-dynamic helper all imports "nl_library_collect_start")
    (set-file-modes helper #o755)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let* ((coding-system-for-read (quote binary))
             (status (call-process helper nil (list t stderr-file) nil)))
        (unless (and (integerp status) (zerop status))
          (error "Static image collector failed (%s): %s" status
                 (with-temp-buffer (insert-file-contents stderr-file nil 0 1000) (buffer-string))))
        (let ((bytes (buffer-string)) targets)
          (unless (= (% (length bytes) 16) 0) (error "Truncated static image collector output"))
          (cl-loop for off from 0 below (length bytes) by 16 do
                   (let* ((field (nelisp-library-runtime--u64 bytes off))
                          (tagged (nelisp-library-runtime--u64 bytes (+ off 8)))
                          (target (logand tagged -8)))
                     (unless (and (>= target #x400000) (< target end))
                       (error "Invalid static image collector target 0x%x" target))
                     (push (list field target (logand tagged 7)) targets)))
          (message "Collected %d static image fields" (length targets))
          (delete-dups targets))))))
(defun nelisp-library-runtime--imports (imports)
  (let ((extra (mapcar (lambda (name) (cons "libc.so.6" name))
                       (list "_setjmp" "longjmp" "malloc" "free" "memcpy" "memset" "strlen" "strcmp" "dladdr" "getauxval" "fopen" "fgets" "fclose" "sscanf"))))
    (delete-dups (append (copy-tree imports) extra))))
(defun nelisp-library-runtime--import-groups (imports)
  (let (groups)
    (dolist (entry imports)
      (let ((group (assoc (car entry) groups)))
        (if group (setcdr group (cons (cdr entry) (cdr group))) (push (list (car entry) (cdr entry)) groups))))
    groups))
;;;###autoload
(defun nelisp-library-runtime-build-linux
    (product version units imports executable image-path app exports output)
  "Build PRODUCT's complete Linux x86-64 runtime from captured native UNITS.
IMPORTS are the executable's (SONAME . SYMBOL) pairs.  EXECUTABLE and
IMAGE-PATH must be the matching stock executable and its cold image.
APP is the UTF-8 Lisp application source (one form, typically `progn'),
EXPORTS is the list of callable Lisp function names, and OUTPUT is the
package directory.  The build verifies the executable digest, walks the
actual image in a private native helper, and resolves each static target
before linking the product.  The stock executable and UNITS remain intact."
  (require (quote nelisp-standalone-build))
  (require (quote nelisp-intern-layout))
  (nelisp-library-runtime--validate-product product)
  (unless (and (consp exports) (cl-every (lambda (name) (and (stringp name) (not (string-empty-p name)) (not (string-search (string 0) name)))) exports))
    (error "Expected a nonempty list of exported Lisp function names"))
  (when (multibyte-string-p app) (setq app (encode-coding-string app (quote utf-8))))
  (let* ((image (nelisp-library-runtime--read-bytes image-path))
         (stock-bytes (nelisp-library-runtime--read-bytes executable))
         (marker nelisp-standalone--build-digest-marker)
         (pos (or (string-search marker stock-bytes) (error "Stock digest missing")))
         (digest-start (+ pos (length marker)))
         (digest (substring stock-bytes digest-start (+ digest-start 32)))
         (trailer-offset (nelisp-library-runtime--image-trailer-offset image digest))
         (symbols (nelisp-library-runtime--symbol-map stock-bytes))
         (end (+ 8 (or (car (rassoc "nl_empty_vector" symbols)) (error "Missing static range boundary"))))
         (scratch (make-temp-file "nl-runtime-library-" t)))
    (unwind-protect
        (progn
          (when (string-search marker stock-bytes (1+ pos)) (error "Ambiguous stock digest"))
          (unless (equal digest (secure-hash (quote sha256)
                                            (concat (substring stock-bytes 0 digest-start) (make-string 32 0)
                                                    (substring stock-bytes (+ digest-start 32))) nil nil t))
            (error "Matching executable has invalid digest"))
          (let ((check (expand-file-name "stock-check" scratch)))
            (nelisp-link-units-dynamic check units imports "_start")
            (unless (equal digest (secure-hash (quote sha256) (nelisp-library-runtime--read-bytes check) nil nil t))
              (error "Captured native units disagree with matching executable")))
          (message "Matching executable digest verified")
          (let* ((imports (nelisp-library-runtime--imports imports))
                 (targets (nelisp-library-runtime--collect-targets units imports symbols image-path image marker digest scratch))
                 (map (nelisp-library-runtime--resolve-map targets symbols units))
                 (prepared (nelisp-library-runtime--replace-units (nelisp-library-runtime-resources-wrap-units (nelisp-library-runtime-resources-rename-imports (copy-tree units))) (append nelisp-library-runtime-resources-replaced (list "nl_fa_field_kind" "nl_os_alloc_chunk" "nl_os_alloc_fixed" "nl_os_free_chunk" "nl_intern_region_init" "nl_cold_move_intern" "nl_os_alloc_fail" "nl_os_exit_process" "nl_cold_open" "nl_boot_application_origin" "nl_cold_extent" "nl_cold_force_reloc_p" "nl_os_write_stdout" "nl_os_write_stderr"
                                                            "nl_cold_diag_bad_header" "nl_cold_diag_bad_reloc"
                                                            "nl_cold_diag_bad_intern" "nl_cold_diag_bad_digest")) marker digest))
                 (entries (cl-loop for field in (quote (create call destroy make_integer make_float make_string get_integer get_float get_string release last_error)) collect (cons field (concat "nl_library_" (symbol-name field)))))
                 (code (nelisp-library-runtime--product-code-unit product (length image) (nelisp-library-runtime--u64 image 8) (length app) map exports end trailer-offset))
                 (abi (nelisp-library-runtime-abi-unit product entries))
                 (float-entry (nelisp-library-runtime--entry-unit "nl_library_make_float" "nl_library_make_float_bits" (list #x48 #x89 #xf2 #x66 #x48 #x0f #x7e #xc6 #xe9 0 0 0 0) 9))
                 (all (append (list (nelisp-library-runtime--data-unit "nl_library_image" image (quote rodata)) (nelisp-library-runtime--data-unit "nl_library_app" app (quote rodata))
                                    (nelisp-library-runtime--data-unit "nl_library_bss_start" 8 (quote bss))) prepared
                              (list (nelisp-library-runtime--data-unit "nl_library_bss_end" 8 (quote bss)) code abi float-entry))))
            (message "Static image targets: %d" (length map))
            (nelisp-library-runtime-write-linux product version all output (nelisp-library-runtime--import-groups imports))))
      (delete-directory scratch t))))

(provide 'nelisp-runtime-library)

;;; nelisp-runtime-library.el ends here

;;; nelisp-runtime-library.el --- Private runtime product linking -*- lexical-binding: t; -*-

(require 'nelisp-library)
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

(defun nelisp-library-runtime-abi-unit (product entries)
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
      :arch 'x86_64 :format 'elf))))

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
} nl_options;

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

(provide 'nelisp-runtime-library)

;;; nelisp-runtime-library.el ends here

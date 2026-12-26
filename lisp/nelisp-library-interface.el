;;; nelisp-library-interface.el --- C interface of a library -*- lexical-binding: t; -*-

;;; Commentary:

;; The parts of a library build that do not depend on the object format:
;; the C types, the export and import lists, the C header and the
;; pkg-config file.  The ELF and PE writers both start from the
;; normalized lists made here, so a library has one interface everywhere.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst nelisp-library--types
  '((i8 . "int8_t") (u8 . "uint8_t") (i16 . "int16_t") (u16 . "uint16_t")
    (i32 . "int32_t") (u32 . "uint32_t") (i64 . "int64_t") (u64 . "uint64_t")
    (pointer . "void *") (double . "double") (void . "void")))

(defconst nelisp-library--c-keywords
  (split-string
   "alignas alignof asm auto bool break case catch char char8_t char16_t char32_t class compl concept const consteval constexpr constinit const_cast continue co_await co_return co_yield decltype default delete do double dynamic_cast else enum explicit export extern false float for friend goto if inline int long mutable namespace new noexcept nullptr operator private protected public register reinterpret_cast requires restrict return short signed sizeof static static_assert static_cast struct switch template this thread_local throw true try typedef typeid typename typeof typeof_unqual union unsigned using virtual void volatile wchar_t while and and_eq bitand bitor not not_eq or or_eq xor xor_eq"))

(defun nelisp-library--c-name (name)
  "Validate NAME and return its spelling as a C/C++ identifier."
  (let ((spelling (if (symbolp name) (symbol-name name) name))
        (case-fold-search nil))
    (unless (and name (stringp spelling)
                 (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" spelling)
                 (not (member spelling nelisp-library--c-keywords)))
      (error "Invalid C identifier: %S" name))
    spelling))

(defun nelisp-library--plist (plist keys)
  "Reject malformed PLIST, unknown KEYS, and duplicate keys."
  (unless (and (proper-list-p plist) (zerop (% (length plist) 2)))
    (error "Expected a property list: %S" plist))
  (let (seen)
    (while plist
      (let ((key (pop plist)))
        (pop plist)
        (unless (memq key keys) (error "Unknown library property: %S" key))
        (when (memq key seen) (error "Duplicate library property: %S" key))
        (push key seen)))))

(defun nelisp-library--exports (entries definitions)
  "Validate ENTRIES against DEFINITIONS and normalize their names."
  (unless (and entries (proper-list-p entries))
    (error "Library build requires a nonempty :exports list"))
  (let ((names (make-hash-table :test 'equal))
        (functions (make-hash-table :test 'eq)))
    (mapcar
     (lambda (entry)
       (nelisp-library--plist entry '(:name :function :args :return))
       (unless (and (plist-get entry :name)
                    (plist-member entry :args) (plist-member entry :return))
         (error "Export requires :name, :args, and :return: %S" entry))
       (let* ((public (nelisp-library--c-name (plist-get entry :name)))
              (function (or (plist-get entry :function) (intern public)))
              (args (plist-get entry :args))
              (result (plist-get entry :return))
              (form (gethash function definitions)))
         (when (gethash public names) (error "Duplicate export: %s" public))
         (unless form (error "Export %s names an unknown function: %S" public function))
         (unless (and (proper-list-p args)
                      (= (length args) (length (nth 2 form)))
                      (cl-every (lambda (type)
                                  (and (assq type nelisp-library--types) (not (eq type 'void))))
                                args)
                      (assq result nelisp-library--types))
           (error "Invalid C signature for %s: %S -> %S" public args result))
         (let ((previous (gethash function functions)))
           (when (and previous (not (equal previous (cons result args))))
             (error "Conflicting export signatures for %S" function))
           (puthash function (cons result args) functions))
         (puthash public t names)
         (list :name public :function function :args args :return result)))
     entries)))

(defun nelisp-library--import-name (symbol)
  "Return SYMBOL without its optional \"@VERSION\" suffix."
  (car (split-string symbol "@")))

(defun nelisp-library--import-symbol (symbol versions)
  "Validate the imported SYMBOL and return its spelling.
With VERSIONS non-nil, accept \"NAME@VERSION\" for an ELF symbol version."
  (let ((spelling (if (symbolp symbol) (symbol-name symbol) symbol))
        (case-fold-search nil))
    (if (and versions (stringp spelling)
             (string-match "\\`\\([^@]+\\)@\\([A-Za-z0-9_.]+\\)\\'" spelling))
        (let ((name (match-string 1 spelling)) (version (match-string 2 spelling)))
          (concat (nelisp-library--c-name name) "@" version))
      (nelisp-library--c-name symbol))))

(defun nelisp-library--imports (entries &optional versions)
  "Normalize ENTRIES of (LIBRARY SYMBOL...) and reject repeated symbols.
VERSIONS allows ELF symbol versions, see `nelisp-library--import-symbol'."
  (unless (proper-list-p entries) (error "Invalid :imports list: %S" entries))
  (let ((libraries (make-hash-table :test 'equal))
        (symbols (make-hash-table :test 'equal)))
    (mapcar
     (lambda (entry)
       (unless (and (proper-list-p entry) (stringp (car entry)) (not (string-empty-p (car entry))) (cdr entry)
                    (not (string-match-p "[[:cntrl:]]" (car entry))))
         (error "Expected (LIBRARY SYMBOL...) in :imports: %S" entry))
       (let ((library (car entry)) (names (mapcar (lambda (symbol) (nelisp-library--import-symbol symbol versions))
                              (cdr entry))))
         (when (gethash library libraries) (error "Duplicate import library: %s" library))
         (puthash library t libraries)
         (dolist (name (mapcar #'nelisp-library--import-name names))
           (when (gethash name symbols) (error "Duplicate imported symbol: %s" name))
           (puthash name t symbols))
         (cons library names)))
     entries)))

(defun nelisp-library--c-declaration (export)
  "Return the C prototype of the normalized EXPORT, without a newline."
  (let ((result (alist-get (plist-get export :return) nelisp-library--types))
        (args (mapcar (lambda (type) (alist-get type nelisp-library--types))
                      (plist-get export :args))))
    (concat result (if (string-suffix-p "*" result) "" " ")
            (plist-get export :name) "("
            (if args (mapconcat #'identity args ", ") "void") ");")))

(defun nelisp-library--header-text (name exports)
  "Return the text of the C and C++ header of library NAME with EXPORTS."
  (let ((guard (concat "NELISP_LIBRARY_"
                       (upcase (replace-regexp-in-string "[^A-Za-z0-9]" "_" name))
                       "_H")))
    (concat "#ifndef " guard "\n#define " guard "\n\n#include <stdint.h>\n\n"
            "#ifdef __cplusplus\nextern \"C\" {\n#endif\n\n"
            (mapconcat (lambda (export) (concat (nelisp-library--c-declaration export) "\n"))
                       exports "")
            "\n#ifdef __cplusplus\n}\n#endif\n\n#endif /* " guard " */\n")))

(defun nelisp-library--pkg-config-text (name version directories libs &optional private)
  "Return the pkg-config text of library NAME at VERSION.
DIRECTORIES is (PREFIX LIBDIR INCLUDEDIR), LIBS the text of the Libs field
and PRIVATE that of Libs.private, which only a static link uses.
A PREFIX based on ${pcfiledir} keeps the file free of build paths."
  (concat "prefix=" (nth 0 directories) "\nlibdir=" (nth 1 directories)
          "\nincludedir=" (nth 2 directories) "\n\n"
          "Name: " name "\n"
          "Description: C interface to " name "\n"
          "Version: " version "\n"
          "Libs: " libs "\n"
          (if private (concat "Libs.private: " private "\n") "")
          "Cflags: -I${includedir}\n"))

(defun nelisp-library--write-metadata (plan filename link-filename)
  "Write PLAN's header and .pc beside FILENAME using LINK-FILENAME for links."
  (let* ((name (plist-get plan :name))
         (header (concat name ".h"))
         (pc (concat name ".pc")))
    (with-temp-file header
      (insert (nelisp-library--header-text name (plist-get plan :exports))))
    (with-temp-file pc
      (insert (nelisp-library--pkg-config-text
               name (plist-get plan :version) '("${pcfiledir}" "${prefix}" "${prefix}")
               (concat "${libdir}/" (or link-filename filename)))))
    (list header pc)))

(provide 'nelisp-library-interface)
;;; nelisp-library-interface.el ends here

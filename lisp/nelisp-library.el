;;; nelisp-library.el --- Restricted Lisp libraries for C -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'lisp-mode)
(require 'subr-x)
(require 'nelisp-aot-compiler)

(declare-function nelisp-library--windows-relocatable "nelisp-library-windows" (plan output))
(declare-function nelisp-library--windows-shared "nelisp-library-windows" (plan output))
(declare-function nelisp-library-windows-executable "nelisp-library-windows" (plan output))
(declare-function nelisp-library--import-lib-name "nelisp-library-windows" (output))
(declare-function nelisp-library--module-definition-name "nelisp-library-windows" (output))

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

(defun nelisp-library--read-source (path)
  "Read restricted AOT definitions from PATH."
  (with-temp-buffer
    (insert-file-contents path)
    (with-syntax-table emacs-lisp-mode-syntax-table
      (let (forms)
        (while (progn (forward-comment (point-max)) (not (eobp)))
          (let ((form (read (current-buffer))))
            (unless (and (proper-list-p form)
                         (or (and (eq (car form) 'defun) (= (length form) 4)
                                  (symbolp (nth 1 form)) (not (memq (nth 1 form) '(nil t)))
                                  (not (keywordp (nth 1 form))) (proper-list-p (nth 2 form)))
                             (eq (car form) 'data-blob)))
              (error "Expected an AOT defun or data-blob in %s: %S" path form))
            (push form forms)))
        (nreverse forms)))))

(defun nelisp-library--normalize-argument (type parameter)
  "Extend a C argument PARAMETER of TYPE to an AOT machine word."
  (pcase type
    ((or 'i8 'i16 'i32 'u8 'u16 'u32)
     (let ((shift (- 64 (string-to-number (substring (symbol-name type) 1)))))
       (list (if (memq type '(i8 i16 i32)) 'sar 'shr)
             (list 'shl parameter shift) shift)))
    (_ parameter)))

(defun nelisp-library--adapt-definition (form types)
  "Adapt FORM's inbound integer arguments according to C TYPES."
  (let (bindings)
    (cl-mapc
     (lambda (parameter type)
       (if (eq type 'double)
           (unless (equal (cdr-safe parameter) '(:type f64))
             (error "Double parameter in %S requires (PARAM :type f64)" (nth 1 form)))
         (unless (and (symbolp parameter) parameter
                      (not (memq parameter '(t &rest &optional))))
           (error "Expected a raw machine-word parameter in %S: %S" (nth 1 form) parameter))
         (let ((value (nelisp-library--normalize-argument type parameter)))
           (unless (eq value parameter)
             (push (list parameter value) bindings)))))
     (nth 2 form) types)
    (if bindings
        (list 'defun (nth 1 form) (nth 2 form)
              (list 'let (nreverse bindings) (nth 3 form)))
      form)))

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

(defun nelisp-library--public-symbols (unit exports)
  "Localize all defined UNIT symbols and append its declared public EXPORTS."
  (let ((by-name (make-hash-table :test 'equal)) symbols aliases)
    (dolist (original (plist-get unit :symbols))
      (let* ((symbol (copy-sequence original))
             (name (plist-get symbol :name)))
        (when (gethash name by-name) (error "Duplicate AOT symbol: %s" name))
        (puthash name symbol by-name)
        (unless (eq (plist-get symbol :section) 'undef)
          (plist-put symbol :bind 'local))
        (push symbol symbols)))
    (dolist (export exports)
      (let* ((public (plist-get export :name))
             (source (symbol-name (plist-get export :function)))
             (symbol (or (gethash source by-name)
                         (error "Export %s was not emitted by the compiler" public))))
        (unless (eq (plist-get symbol :type) 'func)
          (error "Export %s does not name a function" public))
        (if (equal public source)
            (plist-put symbol :bind 'global)
          (when (gethash public by-name)
            (error "Export %s conflicts with an existing symbol" public))
          (let ((alias (copy-sequence symbol)))
            (plist-put alias :name public)
            (plist-put alias :bind 'global)
            (push alias aliases)))))
    (plist-put unit :symbols (nconc (nreverse symbols) (nreverse aliases)))))

(defun nelisp-library--compile (forms exports format)
  "Compile FORMS using EXPORTS and the target ABI selected by FORMAT."
  (let ((by-function (make-hash-table :test 'eq)))
    (dolist (export exports)
      (puthash (plist-get export :function) export by-function))
    (let* ((adapted (mapcar
                     (lambda (form)
                       (let ((export (and (eq (car form) 'defun)
                                          (gethash (nth 1 form) by-function))))
                         (if export
                             (nelisp-library--adapt-definition form (plist-get export :args))
                           form)))
                     forms))
           (unit (nelisp-aot-compile-to-link-unit (cons 'seq adapted) :format format)))
      (nelisp-library--public-symbols unit exports))))

(defun nelisp-library--check-image-keys (spec)
  "Reject keys of SPEC which its kind of output cannot use."
  (let* ((kind (plist-get spec :kind))
         (executable (eq kind 'executable))
         (windows (eq (plist-get spec :target) 'windows-x86_64)))
    (when (and executable (not windows))
      (error "Executables require :target windows-x86_64"))
    (dolist (key (cond (executable '(:exports))
                       ((and windows (eq kind 'shared)) '(:entry :subsystem))
                       (t '(:entry :subsystem :icon :version-info :manifest))))
      (when (plist-member spec key)
        (error "%S does not apply to %S output" key kind)))
    (unless (memq (plist-get spec :subsystem) '(nil console gui))
      (error "Invalid :subsystem: %S" (plist-get spec :subsystem)))))

(defun nelisp-library--entry (entry definitions)
  "Return the export of an executable's ENTRY function from DEFINITIONS."
  (let ((form (and entry (symbolp entry) (gethash entry definitions))))
    (unless (and form (null (nth 2 form)))
      (error "Executable :entry must name a function without arguments: %S" entry))
    (list (list :name (symbol-name entry) :function entry :args nil :return 'i32))))

(defun nelisp-library--prepare (spec)
  "Validate SPEC and return the normalized spec and its source forms."
  (nelisp-library--plist spec '(:name :kind :target :sources :exports :imports :version :output
                                :entry :subsystem :icon :version-info :manifest))
  (let* ((name (plist-get spec :name))
         (kind (plist-get spec :kind))
         (target (plist-get spec :target))
         (sources (plist-get spec :sources))
         (version (or (plist-get spec :version) "0.0.0"))
         (output (plist-get spec :output))
         (case-fold-search nil)
         (definitions (make-hash-table :test 'eq)))
    (unless (and (stringp name) (string-match-p "\\`[A-Za-z0-9_][A-Za-z0-9_.-]*\\'" name))
      (error "Invalid library :name: %S" name))
    (unless (memq kind '(object static shared executable))
      (error "Invalid library :kind: %S" kind))
    (unless (memq target '(linux-x86_64 windows-x86_64))
      (error "Unsupported library :target: %S" target))
    (nelisp-library--check-image-keys spec)
    (unless (and sources (proper-list-p sources) (cl-every #'stringp sources))
      (error "Library :sources must be a nonempty list of paths"))
    (unless (and (stringp version) (string-match-p "\\`[A-Za-z0-9][A-Za-z0-9.+_-]*\\'" version))
      (error "Invalid library :version: %S" version))
    (unless (and (stringp output)
                 (string-match-p "\\`[A-Za-z0-9_][A-Za-z0-9_.+-]*\\'"
                                 (file-name-nondirectory output)))
      (error "Library :output must end in an artifact filename: %S" output))
    (let ((forms (mapcan #'nelisp-library--read-source sources)))
      (dolist (form forms)
        (when (eq (car form) 'defun)
          (let ((function (nth 1 form)))
            (when (gethash function definitions)
              (error "Duplicate AOT definition: %S" function))
            (puthash function form definitions))))
      (list :name name :kind kind :target target :version version
            :output (expand-file-name output) :source-directory default-directory
            :imports (plist-get spec :imports)
            :exports (if (eq kind 'executable)
                         (nelisp-library--entry (plist-get spec :entry) definitions)
                       (nelisp-library--exports (plist-get spec :exports) definitions))
            :subsystem (plist-get spec :subsystem)
            :icon (and (plist-get spec :icon) (expand-file-name (plist-get spec :icon)))
            :version-info (plist-get spec :version-info) :manifest (plist-get spec :manifest)
            :forms forms))))

(defun nelisp-library--run (tool &rest arguments)
  "Run TOOL with literal ARGUMENTS and report any failing diagnostics."
  (with-temp-buffer
    (let ((status (apply #'call-process tool nil (list (current-buffer) t) nil arguments)))
      (unless (eql status 0)
        (error "%s failed (%s): %s" tool status (buffer-string))))))

(defun nelisp-library--elf-object (path unit)
  "Write UNIT as a Linux object at PATH."
  (nelisp-elf-write-binary path (plist-put unit :e-type 'rel))
  (nelisp-library--run "objcopy" "--add-section" ".note.GNU-stack=/dev/null"
                       "--set-section-flags" ".note.GNU-stack=noload,readonly" path)
  (set-file-modes path #o644))

(defun nelisp-library--linux-relocatable (plan output)
  "Write the Linux object or archive in PLAN to staged OUTPUT."
  (let* ((archive (eq (plist-get plan :kind) 'static))
         (object (if archive (concat (plist-get plan :name) ".o") output))
         (unit (nelisp-library--compile (plist-get plan :forms)
                                        (plist-get plan :exports) 'elf)))
    (nelisp-library--elf-object object unit)
    (when archive (nelisp-library--run "ar" "rcsD" output object))))

(defun nelisp-library--imports (entries)
  "Normalize ENTRIES of (LIBRARY SYMBOL...) and reject repeated symbols."
  (unless (proper-list-p entries) (error "Invalid :imports list: %S" entries))
  (let ((libraries (make-hash-table :test 'equal))
        (symbols (make-hash-table :test 'equal)))
    (mapcar
     (lambda (entry)
       (unless (and (proper-list-p entry) (stringp (car entry)) (not (string-empty-p (car entry))) (cdr entry)
                    (not (string-match-p "[[:cntrl:]]" (car entry))))
         (error "Expected (LIBRARY SYMBOL...) in :imports: %S" entry))
       (let ((library (car entry)) (names (mapcar #'nelisp-library--c-name (cdr entry))))
         (when (gethash library libraries) (error "Duplicate import library: %s" library))
         (puthash library t libraries)
         (dolist (name names)
           (when (gethash name symbols) (error "Duplicate imported symbol: %s" name))
           (puthash name t symbols))
         (cons library names)))
     entries)))

(defun nelisp-library--check-imports (unit imports)
  "Check that the shared UNIT's undefined symbols match declared IMPORTS."
  (let* ((undefined (plist-get unit :extern-symbols))
         (declared (apply #'append (mapcar #'cdr imports)))
         (missing (cl-set-difference undefined declared :test #'equal))
         (unused (cl-set-difference declared undefined :test #'equal)))
    (when missing (error "Undeclared shared library imports: %S" missing))
    (when unused (error "Unused shared library imports: %S" unused))))

(defun nelisp-library--linux-shared (plan output)
  "Write the Linux shared library in PLAN to staged OUTPUT."
  (let* ((forms (plist-get plan :forms))
         (exports (plist-get plan :exports))
         (hooks '(nelisp-library-init nelisp-library-fini))
         (imports (nelisp-library--imports (plist-get plan :imports)))
         (search-root (plist-get plan :source-directory)))
    (dolist (hook hooks)
      (let ((form (cl-find hook forms :key #'cadr)))
        (if form
            (unless (and (eq (car form) 'defun) (null (nth 2 form)))
              (error "ELF lifecycle hook must take zero arguments: %S" hook))
          (setq forms (append forms (list (list 'defun hook nil 0)))))))
    (let ((unit (nelisp-library--compile forms exports 'elf)))
      (nelisp-library--check-imports unit imports)
      (dolist (symbol (plist-get unit :symbols))
        ;; ld resolves -init and -fini by global name before localizing.
        (when (member (plist-get symbol :name) (mapcar #'symbol-name hooks))
          (plist-put symbol :bind 'global)))
      (nelisp-library--elf-object "library.o" unit))
    (with-temp-file "exports.map"
      (insert "{\n  global:\n")
      (dolist (export exports)
        (insert "    " (plist-get export :name) ";\n"))
      (insert "  local: *;\n};\n"))
    (apply #'nelisp-library--run
           "ld" "-m" "elf_x86_64" "-shared" "-z" "text" "-z" "defs" "-z" "noexecstack"
           "--hash-style=gnu" "--no-as-needed" "--version-script=exports.map"
           "-soname" (file-name-nondirectory output)
           "-init" "nelisp-library-init" "-fini" "nelisp-library-fini"
           "-o" output "library.o"
           (mapcar (lambda (entry)
                     (let ((library (car entry)))
                       (if (string-search "/" library)
                           (expand-file-name library search-root)
                         (concat "-l:" library))))
                   imports))))

(defun nelisp-library--output-name (plan)
  "Return PLAN's validated output filename."
  (let* ((kind (plist-get plan :kind))
         (target (plist-get plan :target))
         (name (file-name-nondirectory (plist-get plan :output)))
         (suffix (pcase (cons target kind)
                   ('(linux-x86_64 . object) "\\.o")
                   ('(linux-x86_64 . static) "\\.a")
                   ('(linux-x86_64 . shared) "\\.so\\(?:\\.[0-9]+\\)*")
                   ('(windows-x86_64 . object) "\\.obj")
                   ('(windows-x86_64 . static) "\\.lib")
                   ('(windows-x86_64 . shared) "\\.dll")
                   ('(windows-x86_64 . executable) "\\.exe")))
         (case-fold-search nil))
    (unless (string-match-p (concat suffix "\\'") name)
      (error "Invalid output filename for %S %S: %s" target kind name))
    name))

(defun nelisp-library--write-metadata (plan filename link-filename)
  "Write PLAN's header and .pc beside FILENAME using LINK-FILENAME for links."
  (let* ((name (plist-get plan :name))
         (guard (concat "NELISP_LIBRARY_" (upcase (replace-regexp-in-string "[^A-Za-z0-9]" "_" name))
                        "_H"))
         (header (concat name ".h"))
         (pc (concat name ".pc")))
    (with-temp-file header
      (insert "#ifndef " guard "\n#define " guard "\n\n#include <stdint.h>\n\n"
              "#ifdef __cplusplus\nextern \"C\" {\n#endif\n\n")
      (dolist (export (plist-get plan :exports))
        (let* ((result (alist-get (plist-get export :return) nelisp-library--types))
               (args (mapcar (lambda (type) (alist-get type nelisp-library--types))
                             (plist-get export :args))))
          (insert result (if (string-suffix-p "*" result) "" " ")
                  (plist-get export :name) "("
                  (if args (mapconcat #'identity args ", ") "void") ");\n")))
      (insert "\n#ifdef __cplusplus\n}\n#endif\n\n#endif /* " guard " */\n"))
    (with-temp-file pc
      (insert "prefix=${pcfiledir}\nlibdir=${prefix}\nincludedir=${prefix}\n\n"
              "Name: " name "\n"
              "Description: C interface to " name "\n"
              "Version: " (plist-get plan :version) "\n"
              "Libs: ${libdir}/" (or link-filename filename) "\n"
              "Cflags: -I${includedir}\n"))
    (list header pc)))

;;;###autoload
(defun nelisp-library-build (spec)
  "Compile the restricted AOT library described by SPEC.
SPEC is a plist with :name, :kind, :target, :sources, :exports, :imports,
:version and :output.  Windows executables take :entry in place of
:exports.  :subsystem, :icon, :version-info and :manifest describe Windows
images.  See docs/libraries.org for the C types, the import
grammar and examples. Return the absolute path of the primary artifact."
  (let* ((plan (nelisp-library--prepare spec))
         (output (plist-get plan :output))
         (filename (nelisp-library--output-name plan))
         (destination (file-name-directory output))
         (kind (plist-get plan :kind))
         (lock (expand-file-name (concat ".nelisp-library-" (plist-get plan :name) ".lock")
                                 destination)))
    (when (and (plist-get plan :imports) (not (memq kind '(shared executable))))
      (error "Only shared library and executable builds accept :imports"))
    (make-directory destination t)
    ;; Builds of the same package in this directory publish the header,
    ;; pkg-config file, and binary together without competing writers.
    (make-directory lock)
    (unwind-protect
        (nelisp-library--build-staged plan filename destination)
      (delete-directory lock))))

(defun nelisp-library--build-staged (plan filename destination)
  "Write PLAN's FILENAME and companions through staging in DESTINATION."
  (let* ((stage (make-temp-file (expand-file-name ".nelisp-library-" destination) t))
         (default-directory (file-name-as-directory stage))
         (kind (plist-get plan :kind))
         (target (plist-get plan :target)))
    (unwind-protect
        (progn
          (pcase (cons target kind)
            ((or '(linux-x86_64 . object) '(linux-x86_64 . static))
             (nelisp-library--linux-relocatable plan filename))
            ('(linux-x86_64 . shared)
             (nelisp-library--linux-shared plan filename))
            ((or '(windows-x86_64 . object) '(windows-x86_64 . static))
             (require 'nelisp-library-windows)
             (nelisp-library--windows-relocatable plan filename))
            ('(windows-x86_64 . shared)
             (require 'nelisp-library-windows)
             (nelisp-library--windows-shared plan filename))
            ('(windows-x86_64 . executable)
             (require 'nelisp-library-windows)
             (nelisp-library-windows-executable plan filename)))
          (let* ((import (and (eq target 'windows-x86_64) (eq kind 'shared)
                              (nelisp-library--import-lib-name filename)))
                 (companions (unless (eq kind 'executable)
                               (nelisp-library--write-metadata plan filename import)))
                 (files (append companions
                                (and import
                                     (list import (nelisp-library--module-definition-name filename)))
                                (list filename))))
            (nelisp-library--publish files destination))
          (expand-file-name filename destination))
      (delete-directory stage t))))

(defun nelisp-library--publish (files destination)
  "Publish staged FILES in DESTINATION, restoring previous files on error."
  (make-directory "previous")
  (dolist (file files)
    (let ((final (expand-file-name file destination)))
      (when (file-directory-p final)
        (error "Library output already exists as a directory: %s" final))
      (when-let* ((target (file-symlink-p final)))
        (make-symbolic-link target (expand-file-name file "previous")))
      (when (and (not (file-symlink-p final)) (file-exists-p final))
        (copy-file final (expand-file-name file "previous") nil t))))
  (let (published complete)
    (unwind-protect
        (progn
          (dolist (file files)
            (rename-file file (expand-file-name file destination) t)
            (push file published))
          (setq complete t))
      (unless complete
        (dolist (file published)
          (let ((previous (expand-file-name file "previous"))
                (final (expand-file-name file destination)))
            (if (or (file-symlink-p previous) (file-exists-p previous))
                (rename-file previous final t)
              (delete-file final))))))))


(provide 'nelisp-library)
;;; nelisp-library.el ends here

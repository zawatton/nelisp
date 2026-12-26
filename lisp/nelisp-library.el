;;; nelisp-library.el --- Restricted Lisp libraries for C -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'nelisp-aot-compiler)
(require 'nelisp-ar-write)
(require 'nelisp-elf-shared)
(require 'nelisp-library-interface)

(declare-function nelisp-library--windows-relocatable "nelisp-library-windows" (plan output))
(declare-function nelisp-library--windows-shared "nelisp-library-windows" (plan output &optional unit))
(declare-function nelisp-library-windows-executable "nelisp-library-windows" (plan output))
(declare-function nelisp-library--import-lib-name "nelisp-library-windows" (output))
(declare-function nelisp-library--module-definition-name "nelisp-library-windows" (output))

(defun nelisp-library-read-forms (path)
  "Return the list of Lisp forms in the file PATH."
  (with-temp-buffer
    (insert-file-contents path)
    (goto-char (point-min))
    (let (forms)
      ;; Skip comments here: at the end of the buffer `read' could not tell
      ;; a finished file from an unbalanced form.
      (while (progn (while (progn (skip-chars-forward " \t\n\r\f") (eq (char-after) ?\;))
                      (forward-line 1))
                    (not (eobp)))
        (push (read (current-buffer)) forms))
      (nreverse forms))))

(defun nelisp-library--read-source (path)
  "Read restricted AOT definitions from PATH."
  (let ((forms (nelisp-library-read-forms path)))
    (dolist (form forms forms)
      (unless (and (proper-list-p form)
                   (or (and (eq (car form) 'defun) (= (length form) 4)
                            (symbolp (nth 1 form)) (not (memq (nth 1 form) '(nil t)))
                            (not (keywordp (nth 1 form))) (proper-list-p (nth 2 form)))
                       (eq (car form) 'data-blob)))
        (error "Expected an AOT defun or data-blob in %s: %S" path form)))))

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
        ;; The compiler knows these results to be in rax, not in xmm0.
        (when (and (eq (plist-get export :return) 'double)
                   (memq (plist-get (cl-find source (plist-get unit :defuns)
                                             :key (lambda (d) (plist-get d :name)) :test #'equal)
                                    :return-repr)
                         '(raw-i64 raw-ptr)))
          (error "Export %s returns a machine word, not a double" public))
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

(defun nelisp-library-write-bytes (path bytes mode)
  "Write the unibyte string BYTES to PATH and set its file MODE."
  ;; Before its editor image is loaded, the runtime resolves relative names
  ;; against the process directory and not against `default-directory'.
  (let ((coding-system-for-write 'no-conversion)
        (path (expand-file-name path)))
    (write-region bytes nil path nil 'silent)
    (set-file-modes path mode)))

(defun nelisp-library-elf-object-bytes (unit)
  "Return UNIT as a Linux object that asks for a non-executable stack."
  (nelisp-elf--build-rel (append (list :gnu-stack t) unit)))

(defun nelisp-library-elf-archive-bytes (name unit)
  "Return the static archive of the library NAME made from UNIT."
  (nelisp-ar-bytes
   (list (list (concat name ".o") (nelisp-library-elf-object-bytes unit)
               (cl-loop for symbol in (plist-get unit :symbols)
                        when (and (eq (plist-get symbol :bind) 'global)
                                  (not (eq (plist-get symbol :section) 'undef)))
                        collect (plist-get symbol :name))))))

(defun nelisp-library--linux-relocatable (plan output)
  "Write the Linux object or archive in PLAN to staged OUTPUT."
  (let ((unit (nelisp-library--compile (plist-get plan :forms)
                                       (plist-get plan :exports) 'elf)))
    (nelisp-library-write-bytes
     output
     (if (eq (plist-get plan :kind) 'static)
         (nelisp-library-elf-archive-bytes (plist-get plan :name) unit)
       (nelisp-library-elf-object-bytes unit))
     #o644)))

(defun nelisp-library--check-imports (unit imports)
  "Check that the shared UNIT's undefined symbols match declared IMPORTS."
  (let* ((undefined (plist-get unit :extern-symbols))
         (declared (mapcar #'nelisp-library-import-name
                           (apply #'append (mapcar #'cdr imports))))
         (missing (cl-set-difference undefined declared :test #'equal))
         (unused (cl-set-difference declared undefined :test #'equal)))
    (when missing (error "Undeclared shared library imports: %S" missing))
    (when unused (error "Unused shared library imports: %S" unused))))

(defun nelisp-library-elf-imports (imports search-root)
  "Resolve the library names of the normalized IMPORTS to SONAMEs.
A name with a slash is a file below SEARCH-ROOT, which must define the
imported symbols.  Any other name is taken as the SONAME itself, so the
result does not depend on the libraries of the build machine."
  (let ((entries
         (mapcar
          (lambda (entry)
            (if (not (string-search "/" (car entry)))
                entry
              (let* ((file (expand-file-name (car entry) search-root))
                     (library (nelisp-elf-shared-read file)))
                (dolist (symbol (cdr entry))
                  (unless (member (nelisp-library-import-name symbol) (cdr library))
                    (error "%s does not define %s" file symbol)))
                (cons (or (car library) (file-name-nondirectory file)) (cdr entry)))))
          imports)))
    (unless (= (length entries) (length (delete-dups (mapcar #'car entries))))
      (error "Two :imports entries name the same library: %S" (mapcar #'car entries)))
    entries))

(defun nelisp-library--symbol-version (plan)
  "Return the version of the ELF symbols of PLAN: its name and major version."
  (concat (upcase (replace-regexp-in-string "[^A-Za-z0-9]" "_" (plist-get plan :name)))
          "_" (car (split-string (plist-get plan :version) "\\."))))

(defun nelisp-library-elf-shared-bytes (plan unit imports soname)
  "Return the shared library SONAME of PLAN from UNIT and normalized IMPORTS."
  (nelisp-library--check-imports unit imports)
  (let ((hooks (mapcar (lambda (hook)
                         (let ((form (cl-find hook (plist-get plan :forms) :key #'cadr)))
                           (when form
                             (unless (and (eq (car form) 'defun) (null (nth 2 form)))
                               (error "ELF lifecycle hook must take zero arguments: %S" hook))
                             (symbol-name hook))))
                       '(nelisp-library-init nelisp-library-fini))))
    (nelisp-elf-shared-bytes
     unit
     :exports (mapcar (lambda (export) (plist-get export :name)) (plist-get plan :exports))
     :imports (nelisp-library-elf-imports imports (plist-get plan :source-directory))
     :soname soname
     :version (nelisp-library--symbol-version plan)
     :init (nth 0 hooks) :fini (nth 1 hooks))))

(defun nelisp-library--linux-shared (plan output)
  "Write the Linux shared library in PLAN to staged OUTPUT."
  (let ((unit (nelisp-library--compile (plist-get plan :forms) (plist-get plan :exports) 'elf)))
    (nelisp-library-write-bytes
     output
     (nelisp-library-elf-shared-bytes plan unit (nelisp-library--imports (plist-get plan :imports) t)
                                       (file-name-nondirectory output))
     #o755)))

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
         (kind (plist-get plan :kind)))
    (when (and (plist-get plan :imports) (not (memq kind '(shared executable))))
      (error "Only shared library and executable builds accept :imports"))
    (nelisp-library-call-staged
     (plist-get plan :name) destination
     (lambda () (nelisp-library--build-files plan filename)))
    (expand-file-name filename destination)))

(defun nelisp-library-call-staged (name destination function)
  "Call FUNCTION in a staging directory and publish its files in DESTINATION.
FUNCTION returns the relative names of the files that it wrote for library
NAME.  An error leaves the previous files of DESTINATION in place."
  (make-directory destination t)
  ;; Builds of the same package in this directory publish the header,
  ;; pkg-config file, and binary together without competing writers.
  (let ((lock (expand-file-name (concat ".nelisp-library-" name ".lock") destination)))
    (make-directory lock)
    (unwind-protect
        (let* ((stage (make-temp-file (expand-file-name ".nelisp-library-" destination) t))
               (default-directory (file-name-as-directory stage)))
          (unwind-protect
              (nelisp-library--publish (funcall function) destination)
            (delete-directory stage t)))
      (delete-directory lock))))

(defun nelisp-library--build-files (plan filename)
  "Write PLAN's FILENAME and its companions here and return their names."
  (let* ((kind (plist-get plan :kind))
         (target (plist-get plan :target))
         (import (and (eq target 'windows-x86_64) (eq kind 'shared)
                      (progn (require 'nelisp-library-windows)
                             (nelisp-library--import-lib-name filename)))))
    (pcase (cons target kind)
      ((or '(linux-x86_64 . object) '(linux-x86_64 . static))
       (nelisp-library--linux-relocatable plan filename))
      ('(linux-x86_64 . shared)
       (nelisp-library--linux-shared plan filename))
      ((or '(windows-x86_64 . object) '(windows-x86_64 . static))
       (require 'nelisp-library-windows)
       (nelisp-library--windows-relocatable plan filename))
      ('(windows-x86_64 . shared)
       (nelisp-library--windows-shared plan filename))
      ('(windows-x86_64 . executable)
       (require 'nelisp-library-windows)
       (nelisp-library-windows-executable plan filename)))
    (append (unless (eq kind 'executable)
              (nelisp-library--write-metadata plan filename import))
            (and import (list import (nelisp-library--module-definition-name filename)))
            (list filename))))

(defun nelisp-library--publish (files destination)
  "Publish staged FILES in DESTINATION, restoring previous files on error."
  (make-directory (expand-file-name "previous"))
  (dolist (file files)
    (let ((final (expand-file-name file destination)))
      (make-directory (file-name-directory final) t)
      (make-directory (file-name-directory (expand-file-name file "previous")) t)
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
            (rename-file (expand-file-name file) (expand-file-name file destination) t)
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

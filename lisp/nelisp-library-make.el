;;; nelisp-library-make.el --- The --make-library command -*- lexical-binding: t; -*-

;;; Commentary:

;; Writes every Linux form of one library of native functions: object,
;; static archive, shared library, C header and pkg-config file.  Runs on
;; the standalone runtime and needs no compiler, linker or binutils.

;;; Code:

(require 'nelisp-library)
;; The compiler encodes float literals with `frexp', which a runtime that
;; starts without its editor image does not define yet.
(unless (fboundp 'frexp) (load "emacs-cc-floatfns-1" nil t))

(defconst nelisp-library-make--usage
  "Usage: nelisp --make-library SPEC.el [OUTPUT-DIRECTORY]"
  "Usage message of the command.")

(defun nelisp-library-make--read-spec (file)
  "Return the build specification, one unevaluated property list, in FILE."
  (let ((forms (nelisp-library-read-forms file)))
    (unless (= (length forms) 1) (error "Expected one property list in %s" file))
    (nelisp-library--plist (car forms) '(:name :version :sources :exports :imports))
    (car forms)))

(defun nelisp-library-make--link-flag (soname)
  "Return the linker flag for the library SONAME."
  (if (string-match "\\`lib\\([A-Za-z0-9_+-]+\\)\\.so\\(?:\\.[0-9.]+\\)?\\'" soname)
      (concat "-l" (match-string 1 soname))
    (concat "-l:" soname)))

(defun nelisp-library-make--files (plan)
  "Write all files of PLAN below `default-directory' and return their names."
  (let* ((name (plist-get plan :name))
         (version (plist-get plan :version))
         (link (concat "lib/lib" name ".so"))
         (soname (concat "lib" name ".so." (car (split-string version "\\."))))
         (shared (concat link "." version))
         (object (concat "lib/" name ".o"))
         (archive (concat "lib/lib" name ".a"))
         (header (concat "include/" name ".h"))
         (pc (concat "lib/pkgconfig/" name ".pc"))
         (imports (nelisp-library--imports (plist-get plan :imports) t))
         (sonames (mapcar #'car (nelisp-library-elf-imports
                                 imports (plist-get plan :source-directory))))
         (unit (nelisp-library--compile (plist-get plan :forms) (plist-get plan :exports) 'elf)))
    (make-directory (expand-file-name "lib/pkgconfig") t)
    (make-directory (expand-file-name "include") t)
    ;; The shared library checks :imports against the undefined symbols, which
    ;; also protects the object and the archive from misspelled names.
    (nelisp-library-write-bytes
     shared (nelisp-library-elf-shared-bytes plan unit imports soname) #o755)
    (nelisp-library-write-bytes object (nelisp-library-elf-object-bytes unit) #o644)
    (nelisp-library-write-bytes archive (nelisp-library-elf-archive-bytes name unit) #o644)
    (nelisp-library-write-bytes
     header (encode-coding-string (nelisp-library-header-text name (plist-get plan :exports)) 'utf-8)
     #o644)
    (nelisp-library-write-bytes
     pc (encode-coding-string
         (nelisp-library-pkg-config-text
          name version '("${pcfiledir}/../.." "${prefix}/lib" "${prefix}/include")
          (concat "-L${libdir} -l" name)
          (and sonames (mapconcat #'nelisp-library-make--link-flag sonames " ")))
         'utf-8)
     #o644)
    (let ((files (list object archive header pc shared)))
      (dolist (alias (list (concat "lib/" soname) link))
        (unless (equal alias shared)
          (make-symbolic-link (file-name-nondirectory shared) (expand-file-name alias))
          (setq files (append files (list alias)))))
      files)))

;;;###autoload
(defun nelisp-library-make-write (spec-file directory)
  "Write the library described by SPEC-FILE below DIRECTORY.
SPEC-FILE holds a property list with :name, :version, :sources, :exports
and :imports, see docs/libraries.org.  Its relative paths start at the
directory of SPEC-FILE.  Return the names of the files, relative to DIRECTORY."
  (let* ((spec (nelisp-library-make--read-spec spec-file))
         (directory (file-name-as-directory (expand-file-name directory)))
         (default-directory (file-name-directory (expand-file-name spec-file)))
         (plan (nelisp-library--prepare
                (append (list :kind 'shared :target 'linux-x86_64 :output "library.so") spec)))
         files)
    (unless (string-match-p "\\`[0-9]+\\(?:\\.[0-9]+\\)*\\'" (plist-get plan :version))
      (error "Library :version must be numbers separated by dots: %S" (plist-get plan :version)))
    (dolist (hook '(nelisp-library-init nelisp-library-fini))
      (when (cl-find hook (plist-get plan :forms) :key #'cadr)
        (error "%S has no effect in a static archive; build only a shared library" hook)))
    (nelisp-library-call-staged
     (plist-get plan :name) directory
     (lambda () (setq files (nelisp-library-make--files plan))))
    files))

(defun nelisp-library-make-batch ()
  "Run `nelisp-library-make-write' on the remaining command line and exit.
The exit status is 0 on success, 1 for a failed build and 2 for wrong usage."
  (let ((arguments (if (equal (car command-line-args-left) "--")
                       (cdr command-line-args-left)
                     command-line-args-left)))
    (setq command-line-args-left nil)
    (if (or (null arguments) (nthcdr 2 arguments)
            (cl-some (lambda (argument) (string-prefix-p "-" argument)) arguments))
        (progn (message "%s" nelisp-library-make--usage)
               (kill-emacs 2))
      (condition-case failure
          (let ((directory (or (cadr arguments) ".")))
            (dolist (file (nelisp-library-make-write (car arguments) directory))
              (princ (concat (file-name-as-directory directory) file "\n"))))
        (error
         (message "nelisp --make-library: %s" (error-message-string failure))
         (kill-emacs 1)))
      (kill-emacs 0))))

(provide 'nelisp-library-make)
;;; nelisp-library-make.el ends here

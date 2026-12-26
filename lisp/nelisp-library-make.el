;;; nelisp-library-make.el --- The --make-library command -*- lexical-binding: t; -*-

;;; Commentary:

;; Writes every form of one library of native functions for Linux or
;; Windows: object, static archive, shared library, C header and pkg-config
;; file.  Runs on the standalone runtime of either system and needs no
;; compiler, linker or binutils.

;;; Code:

(require 'nelisp-library)

(declare-function nelisp-library--import-lib-name "nelisp-library-windows")
(declare-function nelisp-library--module-definition-name "nelisp-library-windows")
(declare-function nelisp-library--windows-shared "nelisp-library-windows")
(declare-function nelisp-library--windows-unit "nelisp-library-windows" (plan))
(declare-function nelisp-library-windows-object-bytes "nelisp-library-windows" (unit))
(declare-function nelisp-library-windows-archive-bytes "nelisp-library-windows"
                  (name object exports))
;; The compiler encodes float literals with `frexp', which a runtime that
;; starts without its editor image does not define yet.
(unless (fboundp 'frexp) (load "emacs-cc-floatfns-1" nil t))

(defconst nelisp-library-make--usage
  (concat "Usage: nelisp --make-library [--target=TARGET] SPEC.el [OUTPUT-DIRECTORY]\n"
          "TARGET is linux-x86_64 (the default) or windows-x86_64.")
  "Usage message of the command.")

(defconst nelisp-library-make--targets
  '((linux-x86_64 :linux (:sources :imports))
    (windows-x86_64 :windows (:sources :imports :icon :version-info :manifest)))
  "Targets, each with the specification key for it and the keys valid there.")

(defun nelisp-library-make--read-spec (file target)
  "Return the build specification for TARGET in FILE.
FILE holds one unevaluated property list.  The list under :linux or
:windows takes precedence over the common keys."
  (let ((forms (nelisp-library-read-forms file))
        (common '(:name :version :sources :exports :imports))
        spec)
    (unless (= (length forms) 1) (error "Expected one property list in %s" file))
    (setq spec (car forms))
    (nelisp-library--plist spec (append common (mapcar #'cadr nelisp-library-make--targets)))
    ;; Check the lists of all targets, also when building for one.
    (dolist (entry nelisp-library-make--targets)
      (nelisp-library--plist (plist-get spec (nth 1 entry)) (nth 2 entry)))
    (let ((result (copy-sequence (plist-get spec (nth 1 (assq target nelisp-library-make--targets))))))
      (dolist (key common result)
        (when (and (plist-member spec key) (not (plist-member result key)))
          (setq result (append result (list key (plist-get spec key)))))))))

(defun nelisp-library-make--link-flag (soname)
  "Return the linker flag for the library SONAME."
  (if (string-match "\\`lib\\([A-Za-z0-9_+-]+\\)\\.so\\(?:\\.[0-9.]+\\)?\\'" soname)
      (concat "-l" (match-string 1 soname))
    (concat "-l:" soname)))

(defun nelisp-library-make--write-interface (plan libs private)
  "Write the header and pkg-config file of PLAN and return their names.
LIBS and PRIVATE are the linker flags for shared and for static linking."
  (let* ((name (plist-get plan :name))
         (header (concat "include/" name ".h"))
         (pc (concat "lib/pkgconfig/" name ".pc")))
    (nelisp-library-write-bytes
     header (encode-coding-string (nelisp-library-header-text name (plist-get plan :exports)) 'utf-8)
     #o644)
    (nelisp-library-write-bytes
     pc (encode-coding-string
         (nelisp-library-pkg-config-text
          name (plist-get plan :version)
          '("${pcfiledir}/../.." "${prefix}/lib" "${prefix}/include") libs private)
         'utf-8)
     #o644)
    (list header pc)))

(defun nelisp-library-make--linux (plan)
  "Write the Linux files of PLAN below `default-directory'; return their names."
  (let* ((name (plist-get plan :name))
         (version (plist-get plan :version))
         (link (concat "lib/lib" name ".so"))
         (soname (concat "lib" name ".so." (car (split-string version "\\."))))
         (shared (concat link "." version))
         (object (concat "lib/" name ".o"))
         (archive (concat "lib/lib" name ".a"))
         (imports (nelisp-library--imports (plist-get plan :imports) t))
         (sonames (mapcar #'car (nelisp-library-elf-imports
                                 imports (plist-get plan :source-directory))))
         (unit (nelisp-library--compile (plist-get plan :forms) (plist-get plan :exports) 'elf)))
    ;; The shared library checks :imports against the undefined symbols, which
    ;; also protects the object and the archive from misspelled names.
    (nelisp-library-write-bytes
     shared (nelisp-library-elf-shared-bytes plan unit imports soname) #o755)
    (nelisp-library-write-bytes object (nelisp-library-elf-object-bytes unit) #o644)
    (nelisp-library-write-bytes archive (nelisp-library-elf-archive-bytes name unit) #o644)
    (let ((files (append (list object archive)
                         (nelisp-library-make--write-interface
                          plan (concat "-L${libdir} -l" name)
                          (and sonames (mapconcat #'nelisp-library-make--link-flag sonames " ")))
                         (list shared))))
      (dolist (alias (list (concat "lib/" soname) link))
        (unless (equal alias shared)
          (make-symbolic-link (file-name-nondirectory shared) (expand-file-name alias))
          (setq files (append files (list alias)))))
      files)))

(defun nelisp-library-make--windows (plan)
  "Write the Windows files of PLAN below `default-directory'; return their names."
  (require 'nelisp-library-windows)
  (let* ((name (plist-get plan :name))
         (dll (concat name ".dll"))
         (object (concat "lib/" name ".obj"))
         (archive (concat "lib/" name ".lib"))
         (unit (nelisp-library--windows-unit plan))
         (bytes (nelisp-library-windows-object-bytes (copy-sequence unit)))
         (moved (list (cons dll (concat "bin/" dll))
                      (cons (nelisp-library--import-lib-name dll)
                            (concat "lib/" (nelisp-library--import-lib-name dll)))
                      (cons (nelisp-library--module-definition-name dll)
                            (concat "lib/" (nelisp-library--module-definition-name dll))))))
    (make-directory (expand-file-name "bin") t)
    (nelisp-library--windows-shared plan dll (copy-sequence unit))
    (dolist (file moved)
      (rename-file (expand-file-name (car file)) (expand-file-name (cdr file))))
    (nelisp-library-write-bytes object bytes #o644)
    (nelisp-library-write-bytes
     archive (nelisp-library-windows-archive-bytes name bytes (plist-get plan :exports)) #o644)
    (append (list object archive)
            ;; A plain -lNAME would find the static NAME.lib first.
            (nelisp-library-make--write-interface plan (concat "${libdir}/" dll ".lib") nil)
            (mapcar #'cdr moved))))

;;;###autoload
(defun nelisp-library-make-write (spec-file directory &optional target)
  "Write the library described by SPEC-FILE for TARGET below DIRECTORY.
SPEC-FILE holds a property list with :name, :version, :sources, :exports,
:imports, :linux and :windows, see docs/libraries.org.  Its relative paths
start at the directory of SPEC-FILE.  TARGET is `linux-x86_64', the
default, or `windows-x86_64'.
Return the names of the files, relative to DIRECTORY."
  (setq target (or target 'linux-x86_64))
  (unless (assq target nelisp-library-make--targets)
    (error "Unsupported library target: %s" target))
  (let* ((spec (nelisp-library-make--read-spec spec-file target))
         (directory (file-name-as-directory (expand-file-name directory)))
         (default-directory (file-name-directory (expand-file-name spec-file)))
         (windows (eq target 'windows-x86_64))
         (plan (nelisp-library--prepare
                (append (list :kind 'shared :target target
                              :output (if windows "library.dll" "library.so"))
                        spec)))
         files)
    (unless (string-match-p "\\`[0-9]+\\(?:\\.[0-9]+\\)*\\'" (plist-get plan :version))
      (error "Library :version must be numbers separated by dots: %S" (plist-get plan :version)))
    (dolist (hook '(nelisp-library-init nelisp-library-fini))
      (when (cl-find hook (plist-get plan :forms) :key #'cadr)
        (error "%S has no effect in a static archive; build only a shared library" hook)))
    (nelisp-library-call-staged
     (plist-get plan :name) directory
     (lambda ()
       (make-directory (expand-file-name "lib/pkgconfig") t)
       (make-directory (expand-file-name "include") t)
       (setq files (if windows (nelisp-library-make--windows plan)
                     (nelisp-library-make--linux plan)))))
    files))

(defun nelisp-library-make-batch ()
  "Run `nelisp-library-make-write' on the remaining command line and exit.
The exit status is 0 on success, 1 for a failed build and 2 for wrong usage."
  (let ((arguments (if (equal (car command-line-args-left) "--")
                       (cdr command-line-args-left)
                     command-line-args-left))
        (target 'linux-x86_64))
    (setq command-line-args-left nil)
    (when (and arguments (string-prefix-p "--target=" (car arguments)))
      (setq target (cl-find (substring (pop arguments) (length "--target="))
                            nelisp-library-make--targets
                            :key (lambda (entry) (symbol-name (car entry))) :test #'equal)
            target (car target)))
    (if (or (null target) (null arguments) (nthcdr 2 arguments)
            (cl-some (lambda (argument) (string-prefix-p "-" argument)) arguments))
        (progn (message "%s" nelisp-library-make--usage)
               (kill-emacs 2))
      (condition-case failure
          (let ((directory (or (cadr arguments) ".")))
            (dolist (file (nelisp-library-make-write (car arguments) directory target))
              (princ (concat (file-name-as-directory directory) file "\n"))))
        (error
         (message "nelisp --make-library: %s" (error-message-string failure))
         (kill-emacs 1)))
      (kill-emacs 0))))

(provide 'nelisp-library-make)
;;; nelisp-library-make.el ends here

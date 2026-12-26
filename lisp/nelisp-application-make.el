;;; nelisp-application-make.el --- The --make-application command -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Writes one executable file with the runtime, its heap image and an
;; application, for Linux and Windows.  Needs no compiler, linker or other
;; program.  The layout is
;;
;;   runtime | heap image | application files | file list | start form | footer
;;
;; The image starts at a multiple of the page size, because the runtime maps
;; it.  A marker in the header of the runtime sends it to the footer, which
;; `nl_boot_application' in scripts/nelisp-boot-image.el reads.

;;; Code:

(defconst nelisp-application-make--runtime-features (copy-sequence features)
  "Features that a new program has before it loads a file.
Correct only when this file is the first one that the runtime loads.")

(require 'cl-lib)
(require 'nelisp-library)
(require 'nelisp-library-windows)
(require 'nelisp-pe-edit)
(require 'nelisp-application)

(defconst nelisp-application-make--usage
  "Usage: nelisp --make-application [--target=TARGET] [--runtime=FILE] [--image=FILE] SPEC.el [OUTPUT]
TARGET is linux-x86_64 (default) or windows-x86_64."
  "Usage message of the command.")

(defconst nelisp-application-make--directory
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory of this file.")

(defconst nelisp-application-make--chunk 4194304 "Number of bytes copied at once.")

(defconst nelisp-application-make--digest-marker "\177NELISP-BLDDGST\1"
  "Bytes before the 32-byte build digest in a runtime.")

;; ---- bytes ----

(defun nelisp-application-make--read (file &optional start end)
  "Return the bytes of FILE from START to END as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil start end)
    (buffer-string)))

(defun nelisp-application-make--size (file)
  "Return the size of FILE."
  (or (file-attribute-size (file-attributes (file-truename file)))
      (signal 'file-missing (list "Opening input file" "No such file or directory" file))))

(defun nelisp-application-make--append (output bytes)
  "Append the unibyte string BYTES to the file OUTPUT."
  (let ((coding-system-for-write 'no-conversion))
    (write-region bytes nil output t 'silent)))

(defun nelisp-application-make--copy (file start end output)
  "Append the bytes of FILE from START to END to OUTPUT."
  (while (< start end)
    (let* ((next (min end (+ start nelisp-application-make--chunk)))
           (bytes (nelisp-application-make--read file start next)))
      (unless (= (length bytes) (- next start)) (error "%s changed while it was read" file))
      (nelisp-application-make--append output bytes)
      (setq start next))))

(defun nelisp-application-make--pad (output position alignment)
  "Append zeros to OUTPUT, which has POSITION bytes, up to ALIGNMENT."
  (let ((next (* alignment (/ (+ position alignment -1) alignment))))
    (when (> next position)
      (nelisp-application-make--append output (make-string (- next position) 0)))
    next))

(defun nelisp-application-make--find (bytes file &optional start)
  "Return the offset of BYTES in FILE at or after START, or nil."
  (let* ((size (nelisp-application-make--size file))
         (position (or start 0)) (overlap (1- (length bytes))) found)
    (while (and (not found) (< position size))
      (let* ((end (min size (+ position nelisp-application-make--chunk)))
             (index (string-search bytes (nelisp-application-make--read file position end))))
        (cond (index (setq found (+ position index)))
              ((= end size) (setq position size))
              (t (setq position (- end overlap))))))
    found))

;; ---- runtime ----

(defun nelisp-application-make--format (header)
  "Return the target of the program that starts with HEADER."
  (cond ((and (string-prefix-p "\177ELF\2\1" header)
              (equal (substring header 18 20) (unibyte-string 62 0)))
         'linux-x86_64)
        ((string-prefix-p "MZ" header) 'windows-x86_64)))

(defun nelisp-application-make--images (runtime)
  "Return the files where the heap image of RUNTIME may be."
  (let ((directory (file-name-directory (file-truename runtime))))
    (mapcar (lambda (name) (expand-file-name name directory))
            '("nemacs-win32.dump" "nemacs-runtime.dump" "../build/nemacs-win32.dump"
              "../build/nemacs-runtime.dump" "../lib/nelisp/nemacs-runtime.dump"))))

(defun nelisp-application-make--check-runtime (runtime target)
  "Check that RUNTIME is for TARGET and return its build digest."
  (unless (file-regular-p runtime) (error "No runtime for %s at %s" target runtime))
  (let* ((header (nelisp-application-make--read runtime 0 4096))
         (linux (eq target 'linux-x86_64)) (offset (if linux 8 40))
         (marker (nelisp-application-make--marker target)))
    (unless (eq (nelisp-application-make--format header) target)
      (error "%s is not a runtime for %s" runtime target))
    (when (equal (substring header offset (+ offset 8)) marker)
      (error "%s already contains an application" runtime))
    (let ((position (nelisp-application-make--find
                     nelisp-application-make--digest-marker runtime)))
      ;; An older runtime would ignore the application.
      (unless (and position
                   (nelisp-application-make--find "NLAPPEX1" runtime))
        (error "%s cannot start an application; rebuild it" runtime))
      (nelisp-application-make--read runtime (+ position 16) (+ position 48)))))

(defun nelisp-application-make--marker (target)
  "Return the eight header bytes that mark an application for TARGET."
  (if (eq target 'linux-x86_64) "\0NLAPP1\0" "NLAPP1\0\0"))

(defun nelisp-application-make--image (runtime digest file)
  "Return the heap image that belongs to RUNTIME with DIGEST.
FILE names it, or is nil to search the usual places."
  (let ((image (cl-find-if (lambda (candidate)
                             (and (file-regular-p candidate)
                                  (nelisp-application-make--find digest candidate)))
                           (if file (list file) (nelisp-application-make--images runtime)))))
    (unless image
      (if file (error "%s is not an image of %s" file runtime)
        (error "No image of %s found; name it with --image" runtime)))
    ;; The small image that the runtime build makes has no file name handlers.
    (unless (nelisp-application-make--find "nemacs-runtime-dump-reinit" image)
      (error "%s is not a complete image; make one with bake-runtime-dump" image))
    image))

;; ---- specification ----

(defun nelisp-application-make--strings (spec key)
  "Return the list of strings under KEY in SPEC."
  (let ((value (plist-get spec key)))
    (unless (and (proper-list-p value) (cl-every #'stringp value))
      (error "%S must be a list of strings: %S" key value))
    value))

(defun nelisp-application-make--read-spec (file)
  "Return the checked property list in FILE."
  (let* ((forms (nelisp-library-read-forms file)) (spec (car forms)))
    (unless (= (length forms) 1) (error "Expected one property list in %s" file))
    (nelisp-library--plist spec '(:name :version :entry :lisp :load :packages :libraries :data
                                  :subsystem :icon :version-info :manifest))
    (let ((name (plist-get spec :name)) (entry (plist-get spec :entry))
          (version (or (plist-get spec :version) "0.0.0")) (case-fold-search nil))
      (unless (and (stringp name) (string-match-p "\\`[A-Za-z0-9_][A-Za-z0-9_.-]*\\'" name))
        (error "Invalid application :name: %S" name))
      (unless (and (stringp version)
                   (string-match-p "\\`[0-9]+\\(?:\\.[0-9]+\\)*\\'" version))
        (error "Application :version must be numbers separated by dots: %S" version))
      (unless (and entry (symbolp entry) (not (keywordp entry)) (not (eq entry t)))
        (error "Application :entry must name a function: %S" entry))
      (unless (nelisp-application-make--strings spec :lisp)
        (error "Application :lisp must name a file or directory"))
      (unless (memq (plist-get spec :subsystem) '(nil console gui))
        (error "Invalid :subsystem: %S" (plist-get spec :subsystem)))
      (append (list :version version) spec))))

;; ---- application files ----

(defun nelisp-application-make--skip-p (name)
  "Return non-nil for the file NAME of an editor or a version control system."
  (string-match-p "\\`\\.\\|~\\'\\|\\`#.*#\\'" name))

(defun nelisp-application-make--tree (path prefix)
  "Return (NAME . FILE) for the file PATH, or for all files below it.
The files of a directory get PREFIX; PATH itself keeps its base name."
  (cond ((file-directory-p path)
         (cl-loop for name in (directory-files path nil nil t)
                  unless (nelisp-application-make--skip-p name)
                  append (nelisp-application-make--tree
                          (expand-file-name name path)
                          (if (file-directory-p (expand-file-name name path))
                              (concat prefix name "/") prefix))))
        ((file-regular-p path)
         (list (cons (concat prefix (file-name-nondirectory path)) path)))
        (t (signal 'file-missing (list "Opening input file" "No such file or directory" path)))))

(defun nelisp-application-make--requires (file)
  "Return the features that the top level of the Lisp FILE requires."
  (let (result)
    (dolist (form (nelisp-library-read-forms file) result)
      (pcase form
        ;; A third argument allows the library to be absent.
        (`(require ',feature . ,(or 'nil `(,_)))
         (push feature result))))))

(defun nelisp-application-make--libraries (names files)
  "Return (NAME . FILE) for the libraries NAMES and those that they require.
Libraries in the runtime or among FILES, an alist, are left out.  Search the
Lisp files of FILES for requirements too."
  (let ((todo names) (seen (make-hash-table :test 'equal)) result)
    (dolist (file files) (puthash (file-name-base (car file)) t seen))
    (cl-flet ((follow (file)
                (dolist (feature (nelisp-application-make--requires file))
                  (unless (memq feature nelisp-application-make--runtime-features)
                    (push (symbol-name feature) todo)))))
      (dolist (file files)
        (when (string-suffix-p ".el" (car file)) (follow (cdr file))))
      (while todo
        (let ((name (pop todo)))
          (unless (gethash name seen)
            (puthash name t seen)
            (let* ((found (or (locate-library name) (error "Library not found: %s" name)))
                   (source (if (string-suffix-p ".elc" found) (substring found 0 -1) found)))
              (push (cons (concat "lib/" (file-name-nondirectory found)) found) result)
              (when (file-regular-p source) (follow source)))))))
    (nreverse result)))

(defun nelisp-application-make--package (directory)
  "Return (LOAD-DIRECTORY . FILES) of the package in DIRECTORY.
The Lisp files are in DIRECTORY or, if there is one, in its \"src\"."
  (let* ((path (directory-file-name (expand-file-name directory)))
         (prefix (concat "packages/" (file-name-nondirectory path) "/")))
    (unless (file-directory-p path) (error "Package directory not found: %s" directory))
    (cons (if (file-directory-p (expand-file-name "src" path))
              (concat prefix "src")
            (directory-file-name prefix))
          (cl-remove-if (lambda (file)
                          (string-match-p "\\`\\(?:tests?\\|build\\|target\\)/"
                                          (substring (car file) (length prefix))))
                        (nelisp-application-make--tree path prefix)))))

(defun nelisp-application-make--collect (spec)
  "Return (FILES DIRECTORIES LIBRARIES) for SPEC.
FILES are sorted pairs (NAME . FILE), DIRECTORIES the load path and
LIBRARIES the libraries to load before the entry function is called."
  (let* ((lisp (mapcan (lambda (path)
                         (nelisp-application-make--tree (expand-file-name path) "lisp/"))
                       (copy-sequence (nelisp-application-make--strings spec :lisp))))
         (packages (mapcar #'nelisp-application-make--package
                           (nelisp-application-make--strings spec :packages)))
         (own (append lisp (apply #'append (mapcar #'cdr packages))))
         (libraries (nelisp-application-make--libraries
                     (nelisp-application-make--strings spec :libraries) own))
         (data (mapcan (lambda (path)
                         (nelisp-application-make--tree
                          (expand-file-name path)
                          (if (file-directory-p path)
                              (concat "data/" (file-name-nondirectory (directory-file-name path))
                                      "/")
                            "data/")))
                       (copy-sequence (nelisp-application-make--strings spec :data))))
         (files (sort (append own libraries data)
                      (lambda (a b) (string< (car a) (car b)))))
         (first (cl-find-if (lambda (file) (string-suffix-p ".el" (car file))) lisp)))
    (cl-loop for (a b) on files
             when (equal (car a) (car b)) do (error "Two files are named %s" (car a)))
    (dolist (file files)
      (when (string-match-p "[[:cntrl:]\\]" (car file))
        (error "Invalid file name: %S" (car file))))
    (list files
          (append '("lisp") (mapcar #'car packages) (and libraries '("lib")))
          (or (nelisp-application-make--strings spec :load)
              (list (file-name-base
                     (car (or first (error "No Lisp file in :lisp")))))))))

(defun nelisp-application-make--start-form (container index-offset index-size collected entry)
  "Return the text that the runtime evaluates to start the application.
It defines `nelisp-application' and starts it on CONTAINER, a Lisp form."
  (let ((print-length nil) (print-level nil) (print-quoted t) (print-escape-newlines t))
    (concat
     (mapconcat (lambda (form) (concat (prin1-to-string form) "\n"))
                (nelisp-library-read-forms
                 (expand-file-name "nelisp-application.el" nelisp-application-make--directory))
                "")
     (prin1-to-string `(nelisp-application-start ,container ,index-offset ,index-size
                                                 ',(nth 1 collected) ',(nth 2 collected)
                                                 #',entry))
     "\n")))

;; ---- output ----

(defun nelisp-application-make--runtime (spec target runtime output)
  "Write RUNTIME for TARGET, changed for SPEC, to OUTPUT and return its size."
  (let ((header (nelisp-application-make--read runtime 0 4096))
        (size (nelisp-application-make--size runtime)) (from 4096) section)
    (when (eq target 'windows-x86_64)
      (let* ((plan (append (list :kind 'executable
                                 :icon (and (plist-get spec :icon)
                                            (expand-file-name (plist-get spec :icon))))
                           spec))
             (parts (nelisp-pe-edit-add-resources
                     header size (nelisp-library--windows-resources plan output)
                     (or (plist-get spec :subsystem) 'console))))
        (setq header (nth 0 parts) from (nth 1 parts) section (nth 2 parts))))
    (let ((marker (nelisp-application-make--marker target))
          (offset (if (eq target 'linux-x86_64) 8 40)))
      (dotimes (index 8) (aset header (+ offset index) (aref marker index))))
    (nelisp-library-write-bytes output header #o755)
    (nelisp-application-make--copy runtime from size output)
    (setq size (+ (length header) (- size from)))
    (when section
      (setq size (nelisp-application-make--pad output size 512))
      (nelisp-application-make--append output section)
      (setq size (+ size (length section))))
    size))

(defun nelisp-application-make--footer (&rest words)
  "Return the footer with the eight-byte WORDS after its magic."
  (concat "NLAPPEX1"
          (mapconcat (lambda (word)
                       (apply #'unibyte-string
                              (cl-loop for index below 8
                                       collect (logand (ash word (* -8 index)) 255))))
                     words "")))

(defun nelisp-application-make--write (spec target runtime image output)
  "Write the program for SPEC and TARGET from RUNTIME and IMAGE to OUTPUT."
  (let* ((collected (nelisp-application-make--collect spec))
         (position (nelisp-application-make--runtime spec target runtime output))
         (image-size (nelisp-application-make--size image))
         (image-offset (nelisp-application-make--pad output position 4096))
         (index nil))
    (nelisp-application-make--copy image 0 image-size output)
    (setq position (+ image-offset image-size))
    (dolist (file (nth 0 collected))
      (let ((size (nelisp-application-make--size (cdr file))))
        (nelisp-application-make--copy (cdr file) 0 size output)
        (push (list (car file) position size) index)
        (setq position (+ position size))))
    (let* ((names (encode-coding-string
                   (concat "(" (mapconcat #'prin1-to-string (nreverse index) "\n") ")\n") 'utf-8))
           (start (encode-coding-string
                   (nelisp-application-make--start-form
                    (if (eq target 'linux-x86_64) "/proc/self/exe" '(car command-line-args))
                    position (length names) collected (plist-get spec :entry))
                   'utf-8))
           (start-offset (+ position (length names)))
           (total (+ start-offset (length start) 64)))
      (when (> (length start) 1048576) (error "The start form is too large"))
      (nelisp-application-make--append output names)
      (nelisp-application-make--append output start)
      (nelisp-application-make--append
       output (nelisp-application-make--footer total image-offset image-size
                                               start-offset (length start) 0 0))
      (unless (= (nelisp-application-make--size output) total)
        (error "The program has the wrong size")))))

;;;###autoload
(defun nelisp-application-make-write (spec-file target &optional output runtime image)
  "Write the application described by SPEC-FILE for TARGET as one program.
OUTPUT is the name of the program; the default is the application name in
`default-directory'.  RUNTIME and IMAGE are the runtime for TARGET and its
heap image.  Without them use the running runtime, or for Windows the
\"nelisp.exe\" beside it, and the image that belongs to it.  See
docs/executables.org for the specification.  Return the name of the program."
  (unless (memq target '(linux-x86_64 windows-x86_64))
    (error "Unsupported application target: %S" target))
  (let* ((spec (nelisp-application-make--read-spec spec-file))
         (output (expand-file-name
                  (or output (concat (plist-get spec :name)
                                     (if (eq target 'windows-x86_64) ".exe" "")))))
         (running (expand-file-name (or invocation-name "nelisp") invocation-directory))
         (runtime (expand-file-name
                   (or runtime
                       (if (eq (eq system-type 'windows-nt) (eq target 'windows-x86_64)) running
                         (expand-file-name "nelisp.exe" (file-name-directory running))))))
         (image (nelisp-application-make--image
                 runtime (nelisp-application-make--check-runtime runtime target)
                 (and image (expand-file-name image))))
         (source (file-name-directory (expand-file-name spec-file)))
         (name (file-name-nondirectory output)))
    (when (or (equal name "") (file-directory-p output))
      (error "The output must be a file name: %s" output))
    (nelisp-library-call-staged
     (plist-get spec :name) (file-name-directory output)
     (lambda ()
       (let ((staged (expand-file-name name)) (default-directory source))
         (nelisp-application-make--write spec target runtime image staged))
       (list name)))
    output))

(defun nelisp-application-make--options (words)
  "Return (OPTIONS . ARGUMENTS) for the command line WORDS, or nil if wrong."
  (let (options arguments (valid t))
    (dolist (word words)
      (cond ((string-match "\\`--\\(target\\|runtime\\|image\\)=\\(.+\\)\\'" word)
             (push (cons (intern (match-string 1 word)) (match-string 2 word)) options))
            ((string-prefix-p "-" word) (setq valid nil))
            (t (push word arguments))))
    (and valid (memq (length arguments) '(1 2)) (cons options (nreverse arguments)))))

(defun nelisp-application-make-batch ()
  "Run `nelisp-application-make-write' on the remaining command line and exit.
The exit status is 0 on success, 1 for a failed build and 2 for wrong usage."
  (let ((parsed (nelisp-application-make--options
                 (if (equal (car command-line-args-left) "--") (cdr command-line-args-left)
                   command-line-args-left))))
    (setq command-line-args-left nil)
    (unless parsed
      (message "%s" nelisp-application-make--usage)
      (kill-emacs 2))
    (condition-case failure
        (princ (concat (nelisp-application-make-write
                        (nth 1 parsed)
                        (intern (or (cdr (assq 'target (car parsed))) "linux-x86_64"))
                        (nth 2 parsed)
                        (cdr (assq 'runtime (car parsed))) (cdr (assq 'image (car parsed))))
                       "\n"))
      (error (message "nelisp --make-application: %s" (error-message-string failure))
             (kill-emacs 1)))
    (kill-emacs 0)))

(provide 'nelisp-application-make)
;;; nelisp-application-make.el ends here

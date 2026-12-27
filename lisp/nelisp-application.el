;;; nelisp-application.el --- Files inside an application program -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A program made by `nelisp-application-make' is one file: the runtime, its
;; heap image and the files of the application.  This library shows those
;; files as a read-only tree below `nelisp-application-root' through a file
;; name handler, so `load', `require', `insert-file-contents' and the other
;; file functions read them in place.  Nothing is unpacked.
;;
;; The writer copies this file into the start form of each program.  It may
;; therefore use only what the runtime image already holds.

;;; Code:

(defconst nelisp-application-root "/application:/"
  "Directory that holds the files of the running application.")

(defvar nelisp-application--container nil
  "Name of the file that contains the application files.")

(defvar nelisp-application--files (make-hash-table :test 'equal)
  "Map from a name below the root to (OFFSET SIZE), or to t for a directory.
Names have no slash at either end; the root itself is the empty string.")

(defvar nelisp-application--children nil
  "Map from a directory in `nelisp-application--files' to its sorted entries.")

(defun nelisp-application-file (name)
  "Return the absolute name of the application file NAME.
NAME is relative to the root of the application, as in \"data/words.txt\"."
  (expand-file-name name nelisp-application-root))

;; ---- names ----

(defun nelisp-application--inside-p (name)
  "Return non-nil if NAME is the root of the application or below it."
  (or (string-prefix-p nelisp-application-root name)
      (equal (concat name "/") nelisp-application-root)))

(defun nelisp-application--normalize (name)
  "Resolve \".\" and \"..\" in NAME, an absolute name inside the application."
  (let ((result nil) (top (substring nelisp-application-root 0 -1)))
    (dolist (part (split-string (substring name (length top)) "/"))
      (cond ((member part '("" ".")))
            ((equal part "..") (setq result (cdr result)))
            (t (setq result (cons part result)))))
    (concat (mapconcat #'identity (cons top (reverse result)) "/")
            (if (string-suffix-p "/" name) "/" ""))))

(defun nelisp-application--expand-file-name (name &optional directory)
  (setq directory (or directory default-directory))
  (cond ((nelisp-application--inside-p name) (nelisp-application--normalize name))
        ((or (file-name-absolute-p name) (not (nelisp-application--inside-p directory)))
         (nelisp-application--default 'expand-file-name (list name directory)))
        (t (nelisp-application--normalize
            (if (equal name "") (directory-file-name directory)
              (concat (file-name-as-directory directory) name))))))

(defun nelisp-application--key (name)
  "Return the key of the file NAME in `nelisp-application--files'."
  (let ((name (directory-file-name (expand-file-name name)))
        (size (length nelisp-application-root)))
    (if (< (length name) size) "" (substring name size))))

(defun nelisp-application--entry (name)
  "Return the value of NAME in `nelisp-application--files'.
Like the system, find no file under a name that ends in a slash."
  (let ((entry (gethash (nelisp-application--key name) nelisp-application--files)))
    (and (or (eq entry t) (not (string-suffix-p "/" name))) entry)))

(defun nelisp-application--missing (action name)
  "Signal that ACTION found no file NAME."
  (signal 'file-missing (list action "No such file or directory" name)))

;; ---- questions about files ----

(defun nelisp-application--file-exists-p (name)
  (and (nelisp-application--entry name) t))

(defun nelisp-application--file-directory-p (name)
  (eq (nelisp-application--entry name) t))

(defun nelisp-application--file-regular-p (name)
  (consp (nelisp-application--entry name)))

(defun nelisp-application--file-modes (name &optional _flag)
  (let ((entry (nelisp-application--entry name)))
    (and entry (if (eq entry t) #o555 #o444))))

(defun nelisp-application--file-attributes (name &optional id-format)
  (let ((entry (nelisp-application--entry name)))
    (when entry
      ;; Owner and times are those of the program.
      (let ((attributes (copy-sequence (or (file-attributes
                                            (file-truename nelisp-application--container)
                                            id-format)
                                           (make-list 12 0))))
            (directory (eq entry t)))
        (setcar attributes directory)
        (setcar (nthcdr 1 attributes) 1)
        (setcar (nthcdr 7 attributes) (if directory 0 (nth 1 entry)))
        (setcar (nthcdr 8 attributes) (if directory "dr-xr-xr-x" "-r--r--r--"))
        (setcar (nthcdr 10 attributes)
                (if directory (nelisp-application--key name) (car entry)))
        attributes))))

(defun nelisp-application--file-newer-than-file-p (first second)
  (let ((times (mapcar (lambda (name)
                         (file-attribute-modification-time (file-attributes name)))
                       (list first second))))
    (and (car times) (or (null (cadr times)) (time-less-p (cadr times) (car times))) t)))

(defun nelisp-application--file-truename (name &optional _counter _previous)
  (expand-file-name name))

(defun nelisp-application--access-file (name action)
  (unless (nelisp-application--entry name)
    (nelisp-application--missing action name)))

(defun nelisp-application--get-file-buffer (name)
  (let ((name (expand-file-name name)) found)
    (dolist (buffer (buffer-list) found)
      (when (and (not found) (equal (buffer-file-name buffer) name))
        (setq found buffer)))))

;; ---- directories ----

(defun nelisp-application--entries (name)
  "Return the sorted entries of the directory NAME, without \".\" and \"..\"."
  (unless nelisp-application--children
    (setq nelisp-application--children (make-hash-table :test 'equal))
    (maphash (lambda (key _entry)
               (unless (equal key "")
                 (let ((directory (directory-file-name (or (file-name-directory key) ""))))
                   (push (file-name-nondirectory key)
                         (gethash directory nelisp-application--children)))))
             nelisp-application--files)
    (maphash (lambda (key names)
               (puthash key (sort names #'string<) nelisp-application--children))
             nelisp-application--children))
  (let ((entry (nelisp-application--entry name)))
    (cond ((null entry) (nelisp-application--missing "Opening directory" name))
          ((consp entry)
           (signal 'file-error (list "Opening directory" "Not a directory" name))))
    (gethash (nelisp-application--key name) nelisp-application--children)))

(defun nelisp-application--directory-files (directory &optional full match nosort count)
  (when (and count (not (natnump count))) (signal 'wrong-type-argument (list 'natnump count)))
  (let ((case-fold-search nil) (result nil)
        (names (append '("." "..") (nelisp-application--entries directory))))
    (dolist (name names)
      (when (and (or (null match) (string-match-p match name))
                 (or (null count) (< (length result) count)))
        (push (if full (concat (file-name-as-directory (expand-file-name directory)) name) name)
              result)))
    (if nosort result (nreverse result))))

(defun nelisp-application--directory-files-and-attributes
    (directory &optional full match nosort id-format count)
  (mapcar (lambda (name)
            (cons name (file-attributes (expand-file-name name directory) id-format)))
          (directory-files directory full match nosort count)))

(defun nelisp-application--completions (directory)
  "Return the names in DIRECTORY, those of directories with a slash."
  (append (mapcar (lambda (name)
                    (if (file-directory-p (expand-file-name name directory))
                        (concat name "/") name))
                  (nelisp-application--entries directory))
          '("../" "./")))

(defun nelisp-application--file-name-all-completions (prefix directory)
  (all-completions prefix (nelisp-application--completions directory)))

(defun nelisp-application--file-name-completion (prefix directory &optional predicate)
  (let ((default-directory (file-name-as-directory (expand-file-name directory))))
    (try-completion prefix
                    (delete "./" (delete "../" (nelisp-application--completions directory)))
                    predicate)))

;; ---- contents ----

(defun nelisp-application--insert-file-contents (name &optional visit beg end replace)
  (setq name (expand-file-name name))
  (when (and visit (or beg end)) (error "Attempt to visit less than an entire file"))
  (let ((entry (nelisp-application--entry name)) (length 0) (point nil))
    (when visit
      (setq buffer-file-name name)
      (set-visited-file-modtime (if entry nil -1)))
    (cond ((null entry)
           (when visit (set-buffer-modified-p nil))
           (nelisp-application--missing "Opening input file" name))
          ((eq entry t) (signal 'file-error (list "Read error" "Is a directory" name))))
    (when replace (delete-region (point-min) (point-max)))
    (setq point (point))
    (let ((from (min (or beg 0) (nth 1 entry)))
          (to (min (or end (nth 1 entry)) (nth 1 entry)))
          ;; The container has another name; the coding rules want this one.
          (file-coding-system-alist
           (let ((coding (find-operation-coding-system 'insert-file-contents name)))
             (and coding (list (cons "" coding)))))
          (auto-coding-alist
           (let ((coding (auto-coding-alist-lookup name)))
             (and coding (list (cons "" coding))))))
      (when (< from to)
        (setq length (nth 1 (insert-file-contents nelisp-application--container nil
                                                  (+ (car entry) from) (+ (car entry) to))))))
    (goto-char point)
    (when visit
      (when (fboundp 'after-insert-file-set-coding)
        (after-insert-file-set-coding length t))
      (setq buffer-read-only t)
      (setq buffer-saved-size (buffer-size))
      (set-buffer-modified-p nil)
      (setq buffer-undo-list (if (eq buffer-undo-list t) t nil)))
    (list name length)))

(defun nelisp-application--load-name (file nosuffix must-suffix)
  "Return the name that `load' reads for FILE, or nil.
NOSUFFIX and MUST-SUFFIX have the meaning that they have in `load'."
  (let ((names (if nosuffix (list file)
                 (append (mapcar (lambda (suffix) (concat file suffix)) (get-load-suffixes))
                         (unless (and must-suffix (not (file-name-directory file)))
                           (list file)))))
        found)
    (while (and names (not found))
      (when (file-regular-p (car names)) (setq found (car names)))
      (setq names (cdr names)))
    found))

(defun nelisp-application--load (file &optional noerror nomessage nosuffix must-suffix)
  (let ((name (nelisp-application--load-name (expand-file-name file) nosuffix must-suffix)))
    (cond (name (load-with-code-conversion name name noerror nomessage))
          (noerror nil)
          ((file-directory-p file)
           (signal 'file-error (list "Cannot open load file" "Is a directory" file)))
          (t (nelisp-application--missing "Cannot open load file" file)))))

(defun nelisp-application--file-local-copy (name)
  (let ((entry (nelisp-application--entry name)))
    (unless (consp entry) (nelisp-application--missing "Opening input file" name))
    (let ((copy (make-temp-file "application-" nil (file-name-extension name t)))
          (coding-system-for-write 'no-conversion))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally name)
        (write-region nil nil copy nil 'silent))
      copy)))

(defun nelisp-application--copy-file (name newname &optional ok-if-exists &rest _)
  (when (nelisp-application--inside-p (expand-file-name newname))
    (nelisp-application--read-only "Copying file" name newname))
  (when (directory-name-p newname)
    (setq newname (expand-file-name (file-name-nondirectory name) newname)))
  (let ((copy (nelisp-application--file-local-copy name)))
    (unwind-protect
        (progn (copy-file copy newname ok-if-exists)
               (set-file-modes newname #o644))
      (delete-file copy)))
  nil)

(defun nelisp-application--read-only (action &rest names)
  "Signal that ACTION on NAMES would change the application."
  (signal 'file-error (append (list action "Read-only file system") names)))

(defconst nelisp-application--changes
  '((delete-file . "Removing old name") (delete-directory . "Removing directory")
    (delete-directory-internal . "Removing directory")
    (make-directory . "Creating directory") (make-directory-internal . "Creating directory")
    (set-file-modes . "Doing chmod") (set-file-times . "Setting file times")
    (rename-file . "Renaming") (add-name-to-file . "Adding new name")
    (make-symbolic-link . "Making symbolic link"))
  "Operations that would change the application, with GNU's words for them.")

(defun nelisp-application--write-region (_start _end name &rest _)
  (nelisp-application--read-only "Opening output file" (expand-file-name name)))

;; ---- the handler ----

(defconst nelisp-application--operations
  '((expand-file-name . nelisp-application--expand-file-name)
    (file-exists-p . nelisp-application--file-exists-p)
    (file-readable-p . nelisp-application--file-exists-p)
    (file-directory-p . nelisp-application--file-directory-p)
    (file-accessible-directory-p . nelisp-application--file-directory-p)
    (file-executable-p . nelisp-application--file-directory-p)
    (file-regular-p . nelisp-application--file-regular-p)
    (file-writable-p . ignore)
    (file-symlink-p . ignore)
    (file-remote-p . ignore)
    (vc-registered . ignore)
    (file-name-case-insensitive-p . ignore)
    (unhandled-file-name-directory . ignore)
    (file-modes . nelisp-application--file-modes)
    (file-attributes . nelisp-application--file-attributes)
    (file-newer-than-file-p . nelisp-application--file-newer-than-file-p)
    (file-truename . nelisp-application--file-truename)
    (access-file . nelisp-application--access-file)
    (get-file-buffer . nelisp-application--get-file-buffer)
    (directory-files . nelisp-application--directory-files)
    (directory-files-and-attributes . nelisp-application--directory-files-and-attributes)
    (file-name-all-completions . nelisp-application--file-name-all-completions)
    (file-name-completion . nelisp-application--file-name-completion)
    (insert-file-contents . nelisp-application--insert-file-contents)
    (load . nelisp-application--load)
    (file-local-copy . nelisp-application--file-local-copy)
    (copy-file . nelisp-application--copy-file)
    (write-region . nelisp-application--write-region))
  "Functions that answer file operations on application files.")

(defun nelisp-application--default (operation arguments)
  "Run OPERATION on ARGUMENTS without this handler."
  (let ((inhibit-file-name-handlers
         (cons 'nelisp-application-file-handler
               (and (eq inhibit-file-name-operation operation) inhibit-file-name-handlers)))
        (inhibit-file-name-operation operation))
    (apply operation arguments)))

(defun nelisp-application-file-handler (operation &rest arguments)
  "Do the file OPERATION on ARGUMENTS, which name an application file."
  (let ((function (cdr (assq operation nelisp-application--operations)))
        (change (cdr (assq operation nelisp-application--changes))))
    (cond (function (apply function arguments))
          (change (apply #'nelisp-application--read-only change
                         (list (expand-file-name (car arguments)))))
          (t (nelisp-application--default operation arguments)))))

;; ---- start ----

(defun nelisp-application-mount (container files)
  "Show FILES of CONTAINER below `nelisp-application-root'.
Each file is (NAME OFFSET SIZE); OFFSET counts from the start of CONTAINER."
  (setq nelisp-application--container container
        nelisp-application--children nil)
  (clrhash nelisp-application--files)
  (puthash "" t nelisp-application--files)
  (dolist (file files)
    (puthash (car file) (cdr file) nelisp-application--files)
    (let ((name (car file)))
      (while (and (setq name (file-name-directory name))
                  (setq name (directory-file-name name))
                  (not (gethash name nelisp-application--files)))
        (puthash name t nelisp-application--files))))
  (add-to-list 'file-name-handler-alist
               (cons (concat "\\`" (regexp-quote (substring nelisp-application-root 0 -1))
                             "\\(?:/\\|\\'\\)")
                     'nelisp-application-file-handler)))

(defun nelisp-application-start (container index-offset index-size directories libraries entry)
  "Run the application in CONTAINER and exit.
The file list is the Lisp list in the INDEX-SIZE bytes at INDEX-OFFSET.
DIRECTORIES becomes `load-path', LIBRARIES are loaded and ENTRY is called
without arguments.  The words of the command line are in
`command-line-args-left'.  An integer from ENTRY is the exit status.  An
error that nothing handles is reported as in a batch run of GNU Emacs,
with the exit status 255."
  (kill-emacs
   (condition-case err
       (progn
         (nelisp-application-mount
          container
          (with-temp-buffer
            (let ((coding-system-for-read 'utf-8-unix))
              (insert-file-contents container nil index-offset (+ index-offset index-size)))
            (goto-char (point-min))
            (read (current-buffer))))
         (setq load-path (mapcar #'nelisp-application-file directories)
               noninteractive t
               command-line-args-left (cdr command-line-args))
         (dolist (library libraries) (load library nil t))
         (let ((status (funcall entry)))
           (if (integerp status) (logand status 255) 0)))
     ((error quit)
      (message "%s" (error-message-string err))
      255))))

(provide 'nelisp-application)
;;; nelisp-application.el ends here

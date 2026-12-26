;;; emacs-cc-doc-1.el --- documentation primitives -*- lexical-binding: t; -*-

;; Pure-Lisp compatibility for the small doc.c surface exercised in batch.

(defvar text-quoting-style nil
  "Preferred style for quoting text, or nil for automatic selection.")

(defvar emacs-cc-doc-1--subr-docs nil
  "Hash table: C primitive name -> its docstring from `doc-directory''s DOC.")

(defun emacs-cc-doc-1--subr-docs ()
  "Return (building once) the table of the DOC file's function entries.
GNU's etc/DOC holds each primitive as \\037F<name>\\n<docstring>, the
docstring ending with its (fn ...) usage line."
  (or emacs-cc-doc-1--subr-docs
      (let ((built
            (let ((table (make-hash-table :test 'equal))
                  (file (and (boundp 'doc-directory) (stringp doc-directory)
                             (expand-file-name "DOC" doc-directory))))
              (when (and file (file-readable-p file))
                (with-temp-buffer
                  (insert-file-contents file)
                  (goto-char (point-min))
                  (while (search-forward "\037F" nil t)
                    (let ((name (buffer-substring-no-properties
                                 (point) (line-end-position))))
                      (forward-line 1)
                      (let ((start (point))
                            (end (if (search-forward "\037" nil t)
                                     (1- (point))
                                   (point-max))))
                        (puthash name (buffer-substring-no-properties start end)
                                 table)
                        (goto-char end))))))
              table)))
        ;; Keep an empty result uncached: an image baked before
        ;; `doc-directory' is known must still find DOC at run time.
        (when (> (hash-table-count built) 0)
          (setq emacs-cc-doc-1--subr-docs built))
        built)))

(defvar emacs-cc-doc-1--variable-docs nil
  "Cons (BY-POSITION . BY-NAME) for the DOC file's variable entries.
BY-POSITION maps an entry's start offset to its docstring; BY-NAME maps a
variable name to that offset, the integer GNU stores in
`variable-documentation' for a variable defined in C.")

(defun emacs-cc-doc-1--variable-docs ()
  "Return (building once) the DOC file's variable index."
  (or emacs-cc-doc-1--variable-docs
      (let ((by-position (make-hash-table :test 'eql))
            (by-name (make-hash-table :test 'equal))
            (file (and (boundp 'doc-directory) (stringp doc-directory)
                       (expand-file-name "DOC" doc-directory))))
        (when (and file (file-readable-p file))
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min))
            (while (search-forward "\037V" nil t)
              (let ((name (buffer-substring-no-properties
                           (point) (line-end-position))))
                (forward-line 1)
                (let ((start (point))
                      (end (if (search-forward "\037" nil t)
                               (1- (point))
                             (point-max))))
                  (puthash start (buffer-substring-no-properties start end)
                           by-position)
                  (puthash name start by-name)
                  (goto-char end))))))
        (when (> (hash-table-count by-name) 0)
          (setq emacs-cc-doc-1--variable-docs (cons by-position by-name)))
        (cons by-position by-name))))

(defun emacs-cc-doc-1-doc-at (position)
  "Return the DOC docstring stored at integer POSITION, or nil."
  (and (integerp position)
       (gethash (abs position) (car (emacs-cc-doc-1--variable-docs)))))

(defun emacs-cc-doc-1-install-variable-offsets ()
  "Give C-defined variables their DOC offset as `variable-documentation'.
GNU's Snarf-documentation stores that integer; `find-lisp-object-file-name'
reads it to report a variable defined in C source code."
  (let ((by-name (cdr (emacs-cc-doc-1--variable-docs))))
    (maphash
     (lambda (name position)
       (let ((symbol (intern-soft name)))
         (when (and symbol (boundp symbol)
                    (null (symbol-file symbol 'defvar))
                    (let ((doc (get symbol 'variable-documentation)))
                      (or (null doc) (stringp doc))))
           (put symbol 'variable-documentation position))))
     by-name)))

(unless (fboundp 'internal-subr-documentation)
  (defun internal-subr-documentation (function)
    "Return the raw documentation info of a C primitive.

(fn FUNCTION)"
    ;; GNU answers the docstring's offset in etc/DOC, which `documentation'
    ;; then reads; this answers the docstring read from the vendored DOC
    ;; itself, or t (no documentation) for a primitive DOC does not list.
    ;; FUNCTION can also be the (builtin NAME) list compiled code still
    ;; reads from some function cells.
    (let ((name (cond ((eq (car-safe function) 'builtin)
                       (symbol-name (car (cdr function))))
                      ((and (fboundp 'subr-name) (subrp function))
                       (subr-name function)))))
      (if (module-function-p function)
          (aref function 3)
        (or (and name (gethash name (emacs-cc-doc-1--subr-docs)))
            ;; A subr DOC does not list (GNU writes that function in
            ;; Lisp) has no docstring; t means "not a primitive", which
            ;; `documentation' reports as `invalid-function'.
            (if (subrp function) nil t))))))

(unless (fboundp 'Snarf-documentation)
  (defun Snarf-documentation (filename)
    "Used during Emacs initialization to scan the `etc/DOC...' file.

(fn FILENAME)"
    (unless (stringp filename)
      (signal 'wrong-type-argument (list 'stringp filename)))
    (if (string-empty-p filename)
        (signal 'error (list "DOC file invalid at position 0"))
      nil)))

(provide 'emacs-cc-doc-1)
;;; emacs-cc-doc-1.el ends here

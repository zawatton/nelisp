;;; nemacs-gui-compile.el --- byte-compile the XCB frontend packages  -*- lexical-binding: t; -*-

;;; Commentary:

;; The XCB frontend packages are loaded at GUI startup, after the runtime
;; dump.  Their byte code must bind variables exactly as their source does
;; at run time: a `let' of a variable that some other file defines with
;; `defvar' is a dynamic binding there.  GNU's compiler sees only the files
;; a package requires, so it would compile such a `let' as a lexical
;; binding, which silently changes behaviour.  Before compiling, declare
;; every variable defined anywhere in the tree as special, then leave it
;; unbound so that a later `defvar' still sets its value.

;;; Code:

(defconst nemacs-gui-compile--definers
  "^[ \t]*(\\(?:defvar\\|defvar-local\\|defcustom\\|defconst\\)[ \t]+\\([^ \t\n()\";']+\\)"
  "Regexp matching a top-level variable definition and capturing its name.")

(defun nemacs-gui-compile--source-files (root)
  "Return the Lisp sources under ROOT whose variables may be special."
  (let (files)
    (dolist (dir (append (file-expand-wildcards
                          (expand-file-name "packages/*/src" root))
                         (list (expand-file-name "src" root)
                               (expand-file-name "lisp" root))))
      (when (file-directory-p dir)
        (setq files (nconc files (directory-files dir t "\\.el\\'")))))
    (dolist (dir '("vendor/emacs-lisp" "vendor/staged-emacs-lisp"))
      (let ((abs (expand-file-name dir root)))
        (when (file-directory-p abs)
          (setq files (nconc files (directory-files-recursively abs "\\.el\\'"))))))
    files))

(defun nemacs-gui-compile-write-specials ()
  "Batch entry: write the names of all defined variables under ROOT to OUT.
Arguments ROOT and OUT come from `command-line-args-left'."
  (let* ((root (pop command-line-args-left))
         (out (pop command-line-args-left))
         (names (make-hash-table :test 'equal)))
    (with-temp-buffer
      (dolist (file (nemacs-gui-compile--source-files root))
        (erase-buffer)
        (insert-file-contents file)
        (goto-char (point-min))
        (while (re-search-forward nemacs-gui-compile--definers nil t)
          (puthash (match-string-no-properties 1) t names))))
    (let (list)
      (maphash (lambda (name _) (push name list)) names)
      (with-temp-file out
        (prin1 (sort list #'string<) (current-buffer))
        (insert "\n")))))

(defun nemacs-gui-compile--declare-specials (file)
  "Declare each variable named in FILE special, without giving it a value."
  (dolist (name (with-temp-buffer
                  (insert-file-contents file)
                  (read (current-buffer))))
    (let ((symbol (intern name)))
      (unless (or (boundp symbol) (special-variable-p symbol)
                  (keywordp symbol) (memq symbol '(nil t)))
        (eval (list 'defvar symbol nil) t)
        (makunbound symbol)))))

(defun nemacs-gui-compile-file ()
  "Batch entry: compile SOURCE after declaring the variables in SPECIALS.
Arguments SPECIALS and SOURCE come from `command-line-args-left'."
  (let ((specials (pop command-line-args-left))
        (source (pop command-line-args-left)))
    (require 'bytecomp)
    (nemacs-gui-compile--declare-specials specials)
    (setq byte-compile-warnings nil)
    (unless (byte-compile-file source)
      (kill-emacs 1))))

(provide 'nemacs-gui-compile)

;;; nemacs-gui-compile.el ends here

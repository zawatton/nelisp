;;; names.el --- names each library file defines  -*- lexical-binding: t; -*-
;; Usage: emacs -Q --batch -l names.el ROOT OUT
;; OUT gets one line per library: REL<TAB>PROVIDED-P<TAB>NAME...
;; A name is prefixed f: (function cell) or v: (value cell).
(require 'cl-lib)

(defvar libsweep-names nil)
(defvar libsweep-provides nil)

(defun libsweep-add (kind name)
  (when (and name (symbolp name))
    (cl-pushnew (concat kind (symbol-name name)) libsweep-names :test #'equal)))

(defun libsweep-walk (form)
  (when (and (consp form) (symbolp (car form)) (proper-list-p form))
    (let ((name (nth 1 form)))
      (when (eq (car-safe name) 'quote) (setq name (cadr name)))
      (pcase (car form)
        ((or 'defun 'defsubst 'defmacro 'cl-defun 'cl-defsubst 'cl-defmacro
             'define-inline 'cl-defgeneric 'define-skeleton 'defalias
             'define-obsolete-function-alias 'define-compilation-mode)
         (libsweep-add "f:" name))
        ((or 'defvar 'defconst 'defcustom 'defvar-local 'defvaralias
             'define-obsolete-variable-alias)
         (when (or (cddr form) (not (eq (car form) 'defvar)))
           (libsweep-add "v:" name)))
        ((or 'defvar-keymap 'define-abbrev-table) (libsweep-add "v:" name))
        ('easy-menu-define (libsweep-add "v:" name) (libsweep-add "f:" name))
        ((or 'define-minor-mode 'define-globalized-minor-mode
             'easy-mmode-define-minor-mode)
         (libsweep-add "f:" name) (libsweep-add "v:" name))
        ((or 'define-derived-mode 'define-generic-mode)
         (libsweep-add "f:" name)
         (when (symbolp name)
           (libsweep-add "v:" (intern (format "%s-map" name)))
           (libsweep-add "v:" (intern (format "%s-hook" name)))))
        ('provide (when (symbolp name) (push name libsweep-provides)))
        ((or 'progn 'eval-and-compile 'when 'unless 'if 'let 'let*
             'condition-case 'with-suppressed-warnings 'cond 'dolist
             'prog1 'and 'or)
         (dolist (sub (cdr form))
           (libsweep-walk sub)
           (when (eq (car form) 'cond)
             (when (proper-list-p sub) (mapc #'libsweep-walk sub)))))))))

(let ((root (expand-file-name (pop command-line-args-left)))
      (out (pop command-line-args-left)))
  (with-temp-file out
    (let ((outbuf (current-buffer)))
      (dolist (file (sort (directory-files-recursively root "\\.el\\'") #'string<))
        (let ((rel (file-relative-name file root)))
          (unless (string-match-p "\\`\\(leim\\|play\\|obsolete\\)/" rel)
            (setq libsweep-names nil libsweep-provides nil)
            (with-temp-buffer
              (insert-file-contents file)
              (with-syntax-table emacs-lisp-mode-syntax-table
                (condition-case err
                    (while t (libsweep-walk (read (current-buffer))))
                  (end-of-file nil)
                  (error (message "%s: %S" rel err)))))
            (let ((feature (intern (file-name-base file)))
                  (names (nreverse libsweep-names))
                  (provides libsweep-provides))
              (with-current-buffer outbuf
                (insert rel "\t" (if (memq feature provides) "require" "load"))
                (dolist (n names) (insert "\t" n))
                (insert "\n")))))))))

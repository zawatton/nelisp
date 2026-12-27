;;; void-callees.el --- calls of functions the image does not have -*- lexical-binding: t; -*-
;; Scans lisp/, packages/*/src and scripts/nelisp-stdlib-prelude.el for called
;; symbols that are not fbound in the image, not defined or declared in the same
;; file and not guarded there by `fboundp'.  Macros are not expanded.
;;
;;   nelisp --cold-load-from build/nemacs-runtime.dump \
;;     --eval '(mapatoms (lambda (s) (when (fboundp s) (princ s) (terpri))))' > FBOUND
;;   emacs -Q --batch -l tools/ai/void-callees.el FBOUND ROOT [BASELINE]
;;
;; BASELINE (tools/ai/void-callees.baseline) lists names that were already
;; void when the tool was added and are not reviewed; only others fail.
;;
;; Prints "NAME FILE" per unaccepted name that no scanned or vendor file
;; defines (a certain `void-function'); exit status 1 if there is one.  Names
;; defined in some other file are only counted: they need a `require' there.

(require 'cl-lib)

(defconst void-callees-accepted
  '(
    (a . "a binding name in a `nelisp-net--with-memory' spec, not a call")
    (hints . "a binding name in a `nelisp-net--with-memory' spec, not a call")
    (p . "a binding name in a `nelisp-net--with-memory' spec, not a call")
    (result . "a binding name in a `nelisp-net--with-memory' spec, not a call"))
  "Names that may be called although the image does not have them.")

(defvar void-callees--calls nil)
(defvar void-callees--local nil)

(defun void-callees--body (forms)
  (while (consp forms) (void-callees--walk (pop forms))))

(defun void-callees--backquote (x)
  (cond ((memq (car-safe x) '(\, \,@)) (void-callees--walk (cadr x)))
        ((consp x) (void-callees--backquote (car x))
         (void-callees--backquote (cdr x)))
        ((vectorp x) (mapc #'void-callees--backquote x))))

(defun void-callees--define (name)
  (when (symbolp name) (puthash name t void-callees--local)))

(defun void-callees--walk (x)
  (when (consp x)
    (let ((head (car x)) (rest (cdr x)))
      (pcase head
        ('quote (when (memq (car-safe (car-safe rest)) '(defun defmacro defsubst))
                  nil))
        ('function (unless (symbolp (car-safe rest))
                     (void-callees--walk (car-safe rest))))
        ('\` (void-callees--backquote (car-safe rest)))
        ((or 'defun 'defmacro 'defsubst 'cl-defun 'cl-defsubst 'cl-defmacro
             'define-inline)
         (void-callees--define (car-safe rest))
         (void-callees--body (cddr rest)))
        ((or 'cl-defgeneric 'cl-defmethod 'define-minor-mode 'define-derived-mode
             'cl-defstruct)
         (void-callees--define (car-safe rest)))
        ((or 'defalias 'fset)
         (when (eq (car-safe (car-safe rest)) 'quote)
           (void-callees--define (cadr (car rest))))
         (void-callees--body (cdr rest)))
        ('declare-function (void-callees--define (car-safe rest)))
        ('fboundp (when (eq (car-safe (car-safe rest)) 'quote)
                    (void-callees--define (cadr (car rest)))))
        ('lambda (void-callees--body (cdr-safe rest)))
        ((or 'let 'let* 'dlet 'when-let* 'if-let* 'and-let*)
         (let ((b (car-safe rest)))
           (while (consp b)
             (let ((one (pop b)))
               (when (consp one) (void-callees--body (cdr one))))))
         (void-callees--body (cdr-safe rest)))
        ((or 'dolist 'dotimes)
         (void-callees--body (cdr-safe (car-safe rest)))
         (void-callees--body (cdr-safe rest)))
        ('cond (dolist (c rest) (void-callees--body c)))
        ((or 'condition-case 'condition-case-unless-debug)
         (void-callees--walk (cadr rest))
         (dolist (h (cddr rest)) (void-callees--body (cdr-safe h))))
        ((or 'pcase 'pcase-exhaustive 'cl-case 'cl-typecase 'cl-ecase 'cl-etypecase)
         (void-callees--walk (car-safe rest))
         (dolist (c (cdr-safe rest)) (void-callees--body (cdr-safe c))))
        ((or 'pcase-let 'pcase-let* 'cl-destructuring-bind 'cl-flet 'cl-flet*
             'cl-labels 'cl-macrolet 'cl-letf 'cl-letf*)
         (when (memq head '(cl-flet cl-flet* cl-labels cl-macrolet))
           (dolist (f (car-safe rest)) (void-callees--define (car-safe f))))
         (void-callees--body (cdr-safe rest)))
        ((or 'declare 'interactive 'cl-loop 'rx) nil)
        (_ (if (symbolp head)
               (puthash head t void-callees--calls)
             (void-callees--walk head))
           (void-callees--body rest))))))

(defun void-callees--vendor-definitions (root)
  (let ((defined (make-hash-table)))
    (dolist (file (directory-files-recursively
                   (expand-file-name "vendor" root) "\\.el\\'"))
      (with-temp-buffer
        (insert-file-contents file)
        (while (re-search-forward
                "^[ \t]*(\\(?:cl-\\)?def[a-z-]* +'?\\([^ \t\n()]+\\)" nil t)
          (puthash (intern (match-string 1)) t defined))))
    defined))

(defun void-callees-run (fbound-file root &optional baseline)
  (let ((fbound (make-hash-table)) (found (make-hash-table))
        (defined (void-callees--vendor-definitions root)))
    (with-temp-buffer
      (insert-file-contents fbound-file)
      (dolist (n (split-string (buffer-string) "\n" t))
        (puthash (intern n) t fbound)))
    (when baseline
      (with-temp-buffer
        (insert-file-contents baseline)
        (dolist (l (split-string (buffer-string) "\n" t))
          (puthash (intern (car (split-string l " "))) t fbound))))
    (dolist (file (cons (expand-file-name "scripts/nelisp-stdlib-prelude.el" root)
                        (cl-remove-if
                         (lambda (f) (string-match-p "/test/\\|-tests?\\.el\\'" f))
                         (append
                          (directory-files-recursively
                           (expand-file-name "lisp" root) "\\.el\\'")
                          (directory-files-recursively
                           (expand-file-name "packages" root) "\\.el\\'")))))
      (setq void-callees--calls (make-hash-table)
            void-callees--local (make-hash-table))
      (with-temp-buffer
        (insert-file-contents file)
        (with-syntax-table emacs-lisp-mode-syntax-table
          (condition-case nil
              (while t (void-callees--walk (read (current-buffer))))
            (end-of-file nil)
            (error (message "unreadable: %s" file)))))
      (maphash (lambda (s _) (puthash s t defined)) void-callees--local)
      (maphash (lambda (s _)
                 (unless (or (gethash s fbound) (gethash s void-callees--local)
                             (special-form-p s) (keywordp s) (null s)
                             (assq s void-callees-accepted))
                   (unless (gethash s found)
                     (puthash s (file-relative-name file root) found))))
               void-callees--calls))
    (let (names (elsewhere 0))
      (maphash (lambda (s f)
                 (if (gethash s defined)
                     (setq elsewhere (1+ elsewhere))
                   (push (format "%s %s" s f) names)))
               found)
      (dolist (l (sort names #'string<)) (princ (concat l "\n")))
      (message "defined elsewhere: %d" elsewhere)
      names)))

(when (and noninteractive command-line-args-left)
  (let ((args command-line-args-left))
    (setq command-line-args-left nil)
    (kill-emacs (if (apply #'void-callees-run args) 1 0))))

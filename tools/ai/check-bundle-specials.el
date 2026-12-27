;;; check-bundle-specials.el --- Bundled byte code must keep dynamic bindings -*- lexical-binding: t; -*-

;; The bootstrap bundle compiles files through its own wrappers, which keep
;; some forms as source.  A declaration hidden that way leaves the variable
;; undeclared, and a later `let' of it becomes a lexical binding that callees
;; never see.  The byte code is valid, so nothing else notices.
;;
;; This check compiles the same sources again in the same order without the
;; wrappers and compares the dynamic bindings of every compiled function.
;; It first proves on a small broken file that a lost binding is reported.
;;
;; Usage, from the repository root after the bundle was built:
;;   emacs-31.1 --batch -Q -L scripts -L src -l scripts/build-nelisp-bootstrap.el \
;;     -l tools/ai/check-bundle-specials.el -f check-bundle-specials-batch [BYTECODE-DIR]

(require 'bytecomp)
(require 'cl-lib)

(defun check-bundle-specials--walk (object)
  "Return the variables bound dynamically by compiled functions in OBJECT."
  (cond
   ((byte-code-function-p object)
    (append (delq nil (mapcar (lambda (op)
                                (and (eq (car-safe op) 'byte-varbind)
                                     (if (consp (cdr op)) (cadr op) (cdr op))))
                              (byte-decompile-bytecode (aref object 1)
                                                       (aref object 2))))
            (check-bundle-specials--walk (aref object 2))))
   ((vectorp object) (cl-mapcan #'check-bundle-specials--walk (append object nil)))
   ((consp object)
    (let (found)
      (while (consp object)
        (setq found (nconc (check-bundle-specials--walk (pop object)) found)))
      found))))

(defun check-bundle-specials--read (elc)
  "Return a table from each function compiled in ELC to its dynamic bindings.
A value lists one sorted binding list per definition."
  (let ((table (make-hash-table)))
    (with-temp-buffer
      (insert-file-contents elc)
      (goto-char (point-min))
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (and (eq (car-safe form) 'defalias)
                         (eq (car-safe (nth 1 form)) 'quote)
                         (or (byte-code-function-p (nth 2 form))
                             (eq (car-safe (nth 2 form)) 'cons)))
                (push (sort (check-bundle-specials--walk (nthcdr 2 form)) #'string<)
                      (gethash (cadr (nth 1 form)) table)))))
        (end-of-file nil)))
    table))

(defun check-bundle-specials--compare (file bundled reference)
  "Return (LOST . COMPARED) for FILE from tables BUNDLED and REFERENCE."
  (let ((lost nil) (compared 0))
    (maphash
     (lambda (name wanted)
       (let ((got (gethash name bundled)))
         (when got
           (setq compared (1+ compared))
           (unless (equal got wanted)
             (let ((have (apply #'append got)) (missing nil))
               (dolist (var (apply #'append wanted))
                 (if (memq var have)
                     (when (= (length got) (length wanted))
                       (setq have (cl-remove var have :count 1)))
                   (push var missing)))
               (when missing
                 (push (list file name (delete-dups missing)) lost)))))))
     reference)
    (cons lost compared)))

(defun check-bundle-specials--self-test ()
  "Signal an error unless a hidden declaration is reported."
  (let* ((dir (file-name-as-directory (make-temp-file "bundle-specials-" t)))
         (byte-compile-warnings nil)
         (tables
          (mapcar
           (lambda (hidden)
             (let ((file (expand-file-name (if hidden "bad.el" "good.el") dir))
                   (form '(defcustom check-bundle-specials-x t "Doc." :type 'boolean)))
               (with-temp-file file
                 (insert ";;; -*- lexical-binding: t -*-\n")
                 (prin1 (if hidden `(eval ',form t) form) (current-buffer))
                 (insert "\n(defun check-bundle-specials-f ()"
                         " (let ((check-bundle-specials-x nil)) (ignore-errors (foo))))\n"))
               (byte-compile-file file)
               (check-bundle-specials--read (concat file "c"))))
           '(t nil))))
    (delete-directory dir t)
    (unless (and (equal (car (check-bundle-specials--compare "t" (car tables) (cadr tables)))
                        '(("t" check-bundle-specials-f (check-bundle-specials-x))))
                 (null (car (check-bundle-specials--compare "t" (cadr tables) (cadr tables)))))
      (error "check-bundle-specials: the broken sample was not reported"))))

(defun check-bundle-specials-batch ()
  "Compare the bundle with a compile that hides no declaration."
  (check-bundle-specials--self-test)
  (let* ((root (file-name-as-directory nelisp-bootstrap-repo-root))
         (bundle (file-name-as-directory
                  (expand-file-name (or (pop command-line-args-left)
                                        "build/nemacs-bootstrap.el.bytecode")
                                    root)))
         (out (file-name-as-directory (make-temp-file "bundle-specials-" t)))
         (request (make-temp-file "bundle-specials-request-"))
         (vendor nil) (core nil) (pairs nil) (lost nil) (functions 0) (skipped nil))
    (dolist (elc (directory-files-recursively bundle "\\.elc\\'"))
      (let* ((relative (file-relative-name elc bundle))
             (logical (substring relative 0 -1))
             (source (cl-find-if #'file-exists-p
                                 (list (substring elc 0 -1)
                                       (expand-file-name logical root)))))
        (if (not source)
            (push relative skipped)
          (push (list logical elc (expand-file-name relative out)) pairs)
          (if (nelisp-bootstrap--compiled-package-member-p
               (nelisp-bootstrap--logical-name source))
              (push (cons source (expand-file-name relative out)) core)
            (push (cons source (expand-file-name relative out)) vendor)))))
    (with-temp-file request
      (prin1 (list (nreverse vendor) (nreverse core)
                   (nelisp-bootstrap--package-source-dirs))
             (current-buffer)))
    (cl-letf (((symbol-function 'nelisp-bootstrap--preserve-package-definition)
               (lambda (form &rest _) form))
              ((symbol-function 'nelisp-bootstrap--prefer-fx-provider) #'identity))
      ;; Compiling some packages loads definitions of ours over this Emacs's
      ;; `current-column', which the compiler's own warnings call.
      (let* ((command-line-args-left (list request)) (inhibit-message t)
             (column (symbol-function 'current-column))
             (keep (lambda (&rest _) (fset 'current-column column))))
        (advice-add 'byte-compile-file :before keep)
        (unwind-protect (nelisp-bootstrap--compile-bytecode-batch)
          (advice-remove 'byte-compile-file keep)
          (funcall keep))))
    (dolist (pair pairs)
      (let ((result (check-bundle-specials--compare
                     (car pair) (check-bundle-specials--read (nth 1 pair))
                     (check-bundle-specials--read (nth 2 pair)))))
        (setq lost (nconc (car result) lost)
              functions (+ functions (cdr result)))))
    (delete-file request)
    (delete-directory out t)
    (dolist (entry lost)
      (princ (format "LOST %s %s %S\n" (nth 0 entry) (nth 1 entry) (nth 2 entry))))
    (princ (format "bundle-specials: files=%d functions=%d without-source=%d lost=%d\n"
                   (length pairs) functions (length skipped) (length lost)))
    (dolist (file skipped) (princ (format "NO SOURCE %s\n" file)))
    (kill-emacs (if (or lost (zerop functions)) 1 0))))

;;; check-bundle-specials.el ends here

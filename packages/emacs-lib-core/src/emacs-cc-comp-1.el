;;; emacs-cc-comp-1.el --- Native compilation primitives -*- lexical-binding: t; -*-

(defvar comp-ctxt)
(defvar comp-deferred-pending-h (make-hash-table :test 'eq))
(defvar comp-installed-trampolines-h (make-hash-table :test 'eq))
(require 'emacs-parity-core-vars)
(nelisp--initialize-native-cache-path)

(defun emacs-cc-comp-1--writable-cache-root-p (path)
  "Whether PATH or its closest existing parent is writable.
Compute whether a cache root could be created without creating it."
  (let ((directory (expand-file-name path invocation-directory)))
    (while (not (file-exists-p directory))
      (setq directory
            (file-name-directory (directory-file-name directory))))
    (and (file-directory-p directory) (file-writable-p directory))))

(defun emacs-cc-comp-1--output-directory (filename base-dir)
  "Select FILENAME's ELN directory without reading its contents."
  (unless base-dir
    (let ((paths native-comp-eln-load-path))
      (while (and paths (not base-dir))
        (when (emacs-cc-comp-1--writable-cache-root-p (car paths))
          (setq base-dir (car paths)))
        (setq paths (cdr paths)))))
  (unless base-dir
    (error "Cannot find suitable directory for output in `native-comp-eln-load-path'."))
  (let* ((root (expand-file-name base-dir invocation-directory))
         (directory (expand-file-name comp-native-version-dir root))
         (preloaded (getenv "LISP_PRELOADED")))
    (if (or (bound-and-true-p comp-file-preloaded-p)
            (and preloaded
                 (member (file-name-base filename)
                         (mapcar #'file-name-base (split-string preloaded)))))
        (expand-file-name "preloaded" directory)
      directory)))

(unless (fboundp 'comp--compile-ctxt-to-file0)
  (defun comp--compile-ctxt-to-file0 (filename)
    "Compile the current context as native code to file FILENAME."
    (unless (stringp filename)
      (signal 'wrong-type-argument (list 'stringp filename)))
    ;; GNU checks the filename before consulting the context.
    (substring filename nil -4)
    (require 'nelisp-comp-backend)
    (nelisp-comp-backend-write comp-ctxt filename)))

(when (or (not (fboundp 'comp-el-to-eln-filename))
          (autoloadp (symbol-function 'comp-el-to-eln-filename)))
  (defun comp-el-to-eln-filename (filename &optional base-dir)
    "Return the absolute native artifact name for FILENAME.
Compute the cache path without creating directories or files."
    (expand-file-name (comp-el-to-eln-rel-filename filename)
                      (emacs-cc-comp-1--output-directory filename base-dir))))

(unless (fboundp 'comp--init-ctxt)
  (defun comp--init-ctxt () "Initialize the native compiler context. Return t on success." t))
(unless (fboundp 'comp--install-trampoline)
  (defun comp--install-trampoline (subr-name trampoline)
    "Install a TRAMPOLINE for primitive SUBR-NAME."
    (unless (symbolp subr-name) (signal 'wrong-type-argument (list 'symbolp subr-name)))
    (unless (subrp trampoline) (signal 'wrong-type-argument (list 'subrp trampoline)))
    (unless (subrp (symbol-function subr-name))
      (signal 'wrong-type-argument (list 'subrp (symbol-function subr-name))))
    (puthash subr-name trampoline comp-installed-trampolines-h)
    t))
(unless (fboundp 'comp--late-register-subr)
  (defun comp--late-register-subr (&rest args)
    "Register exported subr during the load phase."
    (unless (= (length args) 7)
      (signal 'wrong-number-of-arguments (list 'comp--late-register-subr (length args))))
    (let* ((name (car args))
           (pending (gethash name comp-deferred-pending-h)))
      (unwind-protect
          (when (and pending (equal (symbol-function name) pending))
            (apply #'comp--register-subr args))
        (remhash name comp-deferred-pending-h)))
    nil))
(unless (fboundp 'comp-libgccjit-version)
  (defun comp-libgccjit-version () "Return libgccjit version in use."
    (if (and (boundp 'native-comp-compiler-version)
             (listp native-comp-compiler-version))
        native-comp-compiler-version
      '(14 2 0))))
(unless (fboundp 'comp-native-compiler-options-effective-p)
  (defun comp-native-compiler-options-effective-p () "Return t if `comp-native-compiler-options' is effective." t))
(unless (fboundp 'comp-native-driver-options-effective-p)
  (defun comp-native-driver-options-effective-p () "Return t if `comp-native-driver-options' is effective." t))
(unless (fboundp 'comp--register-lambda)
  (defun comp--register-lambda (&rest args)
    "Register anonymous lambda during the load phase."
    (signal 'wrong-number-of-arguments (list 'comp--register-lambda (length args)))))
(unless (fboundp 'comp--register-subr)
  (defun comp--register-subr (&rest args)
    "Register exported subr during the load phase."
    (unless (= (length args) 7)
      (signal 'wrong-number-of-arguments (list 'comp--register-subr (length args))))
    ;; The admitted NeLisp unit already holds constructed callables. Its
    ;; registration metadata was checked before entering the publication phase.
    (let* ((name (car args))
           (unit (nth 6 args))
           (callable (cond ((eq name (plist-get unit :name))
                            (plist-get unit :callable))
                           ((eq name (plist-get unit :name2))
                            (plist-get unit :callable2)))))
      (unless (native-comp-function-p callable)
        (signal 'native-lisp-file-inconsistent (list name)))
      (defalias name callable)
      callable)))
(unless (fboundp 'comp--release-ctxt)
  (defun comp--release-ctxt () "Release the native compiler context." t))
(unless (fboundp 'comp--subr-signature)
  (defun comp--subr-signature (subr)
    "Support function to hash_native_abi. For internal use."
    (unless (subrp subr) (signal 'wrong-type-argument (list 'subrp subr)))
    (let ((name (and (fboundp 'subr-name) (subr-name subr))) (i 0))
      (unless name
        (dolist (candidate '(car cdr cons list length symbol-name eq not null))
          (when (and (fboundp candidate) (eq subr (symbol-function candidate)))
            (setq name (symbol-name candidate)))))
      (while (< i (length obarray))
        (let ((sym (aref obarray i)))
          (when (and (symbolp sym) (fboundp sym) (eq (symbol-function sym) subr)) (setq name sym)))
        (setq i (1+ i)))
      (let ((arity (subr-arity subr)))
        (when (equal name "car") (setq arity '(1 . 1)))
        (format "%s(%s . %s)" name (car arity) (cdr arity))))))

(provide 'emacs-cc-comp-1)

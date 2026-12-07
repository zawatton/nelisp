;;; emacs-cc-comp-1.el --- Native compilation primitives -*- lexical-binding: t; -*-

(defvar comp-ctxt)
(defvar comp-native-version-dir "31.1-ba35c031")
(defvar native-comp-eln-load-path)
(defvar emacs-cc-comp-1--default-eln-load-path nil)

(defun emacs-cc-comp-1--initialize-cache-path ()
  "Initialize the cache list from this process's directory defaults."
  (when (or (not (boundp 'native-comp-eln-load-path))
            (eq native-comp-eln-load-path emacs-cc-comp-1--default-eln-load-path))
    (setq emacs-cc-comp-1--default-eln-load-path
          (list (expand-file-name "eln-cache/" (or (bound-and-true-p user-emacs-directory)
                                                    "~/.emacs.d/"))
                (expand-file-name "../native-lisp/" (or (bound-and-true-p data-directory)
                                                       default-directory)))
          native-comp-eln-load-path emacs-cc-comp-1--default-eln-load-path)))

(emacs-cc-comp-1--initialize-cache-path)
(defvaralias 'native-comp-deferred-compilation 'native-comp-jit-compilation)

(defun emacs-cc-comp-1--writable-cache-root-p (path)
  "Whether PATH or its closest existing parent is writable.
Compute whether a cache root could be created without creating it."
  (let ((directory (expand-file-name path invocation-directory)))
    (while (not (file-exists-p directory))
      (setq directory
            (file-name-directory (directory-file-name directory))))
    (and (file-directory-p directory) (file-writable-p directory))))

(unless (fboundp 'comp--compile-ctxt-to-file0)
  (defun comp--compile-ctxt-to-file0 (filename)
    "Compile the current context as native code to file FILENAME."
    (unless (stringp filename)
      (signal 'wrong-type-argument (list 'stringp filename)))
    ;; GNU checks the filename before consulting the context.
    (substring filename nil -4)
    (require 'nelisp-comp-backend)
    (nelisp-comp-backend-write comp-ctxt filename)))

(unless (fboundp 'comp-el-to-eln-filename)
  (defun comp-el-to-eln-filename (filename &optional base-dir)
    "Return the absolute native artifact name for FILENAME.
Compute the cache path without creating directories or files."
    (let ((relative (comp-el-to-eln-rel-filename filename)))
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
        (when (or (bound-and-true-p comp-file-preloaded-p)
                  (and preloaded
                       (member (file-name-base filename)
                               (mapcar #'file-name-base (split-string preloaded)))))
          (setq directory (expand-file-name "preloaded" directory)))
        (expand-file-name relative directory)))))

(unless (fboundp 'comp--init-ctxt)
  (defun comp--init-ctxt () "Initialize the native compiler context. Return t on success." t))
(unless (fboundp 'comp--install-trampoline)
  (defun comp--install-trampoline (subr-name trampoline)
    "Install a TRAMPOLINE for primitive SUBR-NAME."
    (unless (symbolp subr-name) (signal 'wrong-type-argument (list 'symbolp subr-name)))
    (unless (subrp trampoline) (signal 'wrong-type-argument (list 'subrp trampoline))) t))
(unless (fboundp 'comp--late-register-subr)
  (defun comp--late-register-subr (&rest args)
    "Register exported subr during the load phase."
    (signal 'wrong-number-of-arguments (list 'comp--late-register-subr (length args)))))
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
    (signal 'wrong-number-of-arguments (list 'comp--register-subr (length args)))))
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

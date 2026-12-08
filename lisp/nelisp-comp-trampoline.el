;;; nelisp-comp-trampoline.el --- Runtime dispatch for advised primitives -*- lexical-binding: t; -*-

(require 'emacs-cc-comp-1)
(require 'comp-common)

(defun comp-trampoline-search (subr-name)
  "Return the installed or cached trampoline for SUBR-NAME, if any."
  (or (gethash subr-name comp-installed-trampolines-h)
      (when native-comp-enable-subr-trampolines
        (let ((relative (comp-trampoline-filename subr-name))
              (directories (if (stringp native-comp-enable-subr-trampolines)
                               (list (expand-file-name native-comp-enable-subr-trampolines
                                                       invocation-directory))
                             (and comp-native-version-dir (comp-eln-load-path-eff)))))
          (seq-some
           (lambda (dir)
             (let ((file (expand-file-name relative dir)))
               (when (file-regular-p file)
                 (require 'emacs-cc-comp-2)
                 (condition-case nil
                     (plist-get (nelisp--load-eln-registration file) :callable)
                   (error nil)))))
           directories)))))

(defun nelisp-comp--install-subr-trampoline (subr-name)
  "Set up symbol dispatch for calls to the primitive SUBR-NAME."
  (when native-comp-enable-subr-trampolines
    (let ((primitive (symbol-function subr-name)))
      (when (and (subr-primitive-p primitive)
                 (equal (symbol-name subr-name) (subr-name primitive))
                 (not (special-form-p subr-name))
                 (not (memq subr-name native-comp-never-optimize-functions))
                 (not (gethash subr-name comp-installed-trampolines-h)))
        (let ((trampoline (comp-trampoline-search subr-name)))
          (if trampoline
              (comp--install-trampoline subr-name trampoline)
            ;; The leaf backend has no anonymous or primitive-import
            ;; lowering. Symbol calls can already follow advice, and
            ;; captured primitive objects still execute the original.
            (puthash subr-name (lambda (&rest args) (apply subr-name args))
                     comp-installed-trampolines-h)))))))

(provide 'nelisp-comp-trampoline)

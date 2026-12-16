;;; emacs-stub-bulk-stale-stubs-test.el --- stale bulk-stub audit -*- lexical-binding: t; -*-

(require 'ert)
(require 'seq)

(defconst emacs-stub-bulk-stale-stubs-test--repo-root
  (expand-file-name "../../../"
                    (file-name-directory (or load-file-name buffer-file-name))))
(add-to-list 'load-path
             (expand-file-name "scripts" emacs-stub-bulk-stale-stubs-test--repo-root))
(add-to-list 'load-path
             (expand-file-name "src" emacs-stub-bulk-stale-stubs-test--repo-root))
(load (expand-file-name "scripts/build-nelisp-bootstrap.el"
                        emacs-stub-bulk-stale-stubs-test--repo-root)
      nil t)

(defconst emacs-stub-bulk-stale-stubs-test--names
  '(backward-delete-char make-directory-autoloads mkdir remove-hook
    update-directory-autoloads))

(defconst emacs-stub-bulk-stale-stubs-test--source
  (let ((file (locate-library "emacs-stub-bulk")))
    (when (and file (string-match-p "\\.elc\\'" file))
      (setq file (substring file 0 -1)))
    file))

(defun emacs-stub-bulk-stale-stubs-test--manifest-names ()
  "Return the names from `emacs-stub-bulk'’s batched defun manifest."
  (with-temp-buffer
    (insert-file-contents emacs-stub-bulk-stale-stubs-test--source)
    (goto-char (point-min))
    (let ((read-eval nil) names)
      (condition-case nil
          (while t
            (let* ((form (read (current-buffer)))
                   (binding (and (eq (car-safe form) 'let)
                                 (assq '--stub-defuns-- (cadr form)))))
              (when binding
                (setq names (cadr (cadr binding))))))
        (end-of-file nil))
      names)))

(defun emacs-stub-bulk-stale-stubs-test--defines-p (form name)
  "Return non-nil if FORM contains a definition of NAME."
  (or (and (memq (car-safe form) '(defun defmacro defsubst))
           (eq (cadr form) name))
      (and (consp form)
           (or (emacs-stub-bulk-stale-stubs-test--defines-p
                (car form) name)
               (emacs-stub-bulk-stale-stubs-test--defines-p
                (cdr form) name)))))

(defun emacs-stub-bulk-stale-stubs-test--contains-definition-p (file name)
  "Return non-nil if FILE defines NAME at any top-level nesting depth."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((read-eval nil) found)
      (condition-case nil
          (while (and (not found) t)
            (setq found
                  (emacs-stub-bulk-stale-stubs-test--defines-p
                   (read (current-buffer)) name)))
        (end-of-file nil))
      found)))

(defun emacs-stub-bulk-stale-stubs-test--gnu-definition-names (form)
  "Return function names defined or autoloaded inside GNU source FORM."
  (let ((name (cond
               ((memq (car-safe form) '(defun defmacro defsubst))
                (cadr form))
               ((memq (car-safe form) '(autoload defalias))
                (let ((quoted-name (cadr form)))
                  (and (eq (car-safe quoted-name) 'quote)
                       (cadr quoted-name)))))))
    (if name
        (list name)
      (when (consp form)
        (append (emacs-stub-bulk-stale-stubs-test--gnu-definition-names
                 (car form))
                (emacs-stub-bulk-stale-stubs-test--gnu-definition-names
                 (cdr form)))))))

(ert-deftest emacs-stub-bulk-stale-stubs-test/manifest-excludes-loaded-gnu-functions ()
  (let* ((names emacs-stub-bulk-stale-stubs-test--names)
         (sorted (sort (copy-sequence (mapcar #'symbol-name names)) #'string<)))
    (should (= (length names) 5))
    (should (equal (secure-hash 'sha256 (mapconcat #'identity sorted "\n"))
                   "9ae4dc0cf1d5e1ec0aa7b9d48dd33835a764aa16c09d349cc159d2cd22dbca19"))
    (should-not (seq-intersection names
                                  (emacs-stub-bulk-stale-stubs-test--manifest-names)))))

(ert-deftest emacs-stub-bulk-stale-stubs-test/reload-does-not-mark-gnu-definitions-as-stubs ()
  (let ((saved (mapcar (lambda (name)
                         (list name (and (fboundp name) (symbol-function name))
                               (get name 'emacs-stub-bulk)))
                       emacs-stub-bulk-stale-stubs-test--names)))
    (unwind-protect
        (progn
          (dolist (name emacs-stub-bulk-stale-stubs-test--names)
            (fmakunbound name)
            (put name 'emacs-stub-bulk nil))
          (load emacs-stub-bulk-stale-stubs-test--source nil 'no-message)
          (should-not
           (seq-filter (lambda (name) (get name 'emacs-stub-bulk))
                       emacs-stub-bulk-stale-stubs-test--names)))
      (dolist (entry saved)
        (if (nth 1 entry)
            (fset (car entry) (nth 1 entry))
          (fmakunbound (car entry)))
        (if (nth 2 entry)
            (put (car entry) 'emacs-stub-bulk (nth 2 entry))
          (put (car entry) 'emacs-stub-bulk nil))))))

(ert-deftest emacs-stub-bulk-stale-stubs-test/remove-hook-has-no-compatibility-override ()
  (dolist (library '("emacs-stub" "nemacs-runtime-stdlib-extra"))
    (let ((file (locate-library library)))
      (when (and file (string-match-p "\\.elc\\'" file))
        (setq file (substring file 0 -1)))
      (should file)
      (should-not
       (emacs-stub-bulk-stale-stubs-test--contains-definition-p
        file 'remove-hook)))))

(ert-deftest emacs-stub-bulk-stale-stubs-test/gnu-31-definitions-are-public-commands ()
  (skip-unless (and (= emacs-major-version 31) (= emacs-minor-version 1)))
  (dolist (name emacs-stub-bulk-stale-stubs-test--names)
    (should (fboundp name))
    (should (commandp name))
    (should (interactive-form name)))
  (should (eq (symbol-function 'backward-delete-char) 'delete-backward-char))
  (should (eq (symbol-function 'mkdir) 'make-directory))
  (should (string-suffix-p "/lisp/obsolete/autoload.elc"
                           (symbol-file 'make-directory-autoloads)))
  (should (string-suffix-p "/lisp/obsolete/autoload.elc"
                           (symbol-file 'update-directory-autoloads)))
  (should (string-suffix-p "/lisp/subr.elc" (symbol-file 'remove-hook))))

(ert-deftest emacs-stub-bulk-stale-stubs-test/genuine-gnu-definitions-enter-early-subr-source ()
  (let* ((relative "vendor/staged-emacs-lisp/subr.el")
         (file (expand-file-name relative
                                 emacs-stub-bulk-stale-stubs-test--repo-root))
         (source (nelisp-bootstrap--early-gnu-source file relative))
         (forms (with-temp-buffer
                  (insert source)
                  (goto-char (point-min))
                  (let ((read-eval nil) forms)
                    (condition-case nil
                        (while t (push (read (current-buffer)) forms))
                      (end-of-file nil))
                    (nreverse forms))))
         (selected (sort
                    (cl-remove-duplicates
                     (apply #'append
                            (mapcar
                             #'emacs-stub-bulk-stale-stubs-test--gnu-definition-names
                             forms))
                     :test #'eq)
                    (lambda (left right)
                      (string< (symbol-name left) (symbol-name right)))))
         (matched (cl-remove-if-not
                   (lambda (name) (memq name emacs-stub-bulk-stale-stubs-test--names))
                   selected)))
    (should (= (length matched) 5))
    (should (equal (secure-hash 'sha256
                                (mapconcat #'symbol-name matched "\n"))
                   "9ae4dc0cf1d5e1ec0aa7b9d48dd33835a764aa16c09d349cc159d2cd22dbca19"))
    (dolist (form '("(defalias 'backward-delete-char #'delete-backward-char)"
                    "(defalias 'mkdir #'make-directory)"
                    "(autoload 'make-directory-autoloads \"autoload\" nil t)"
                    "(autoload 'update-directory-autoloads \"autoload\" nil t)"
                    "(defun remove-hook (hook function &optional local)"))
      (should (string-match-p (regexp-quote form) source)))))

(provide 'emacs-stub-bulk-stale-stubs-test)
;;; emacs-stub-bulk-stale-stubs-test.el ends here

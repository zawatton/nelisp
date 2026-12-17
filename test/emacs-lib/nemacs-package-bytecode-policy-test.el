;;; nemacs-package-bytecode-policy-test.el --- Preserve hot provider bodies -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

(defconst nemacs-package-bytecode-policy--root
  (expand-file-name "../.." (file-name-directory
                            (or load-file-name buffer-file-name))))
(dolist (dir '("scripts" "src"))
  (add-to-list 'load-path (expand-file-name dir nemacs-package-bytecode-policy--root)))
(require 'build-nelisp-bootstrap)

(defvar nemacs-package-bytecode-policy--hook nil)

(defun nemacs-package-bytecode-policy--assert-source-provider (name &optional member)
  "Compile and load NAME's real provider without demoting its FX body."
  (let* ((member (or member "files-standalone-buffer.el"))
         (old (and (fboundp name) (symbol-function name)))
         (other 'nemacs-package-bytecode-policy--other)
         (file (make-temp-file "package-provider-" nil ".el"))
         (elc (concat file "c"))
         (owners (cons (make-hash-table :test #'eq) (make-hash-table :test #'eq)))
         (byte-compile-dest-file-function (lambda (_) elc)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ";;; -*- lexical-binding: t; -*-\n")
            (let ((body (with-temp-buffer
                          (insert-file-contents
                           (expand-file-name (concat "packages/emacs-lib-core/src/" member)
                                             nemacs-package-bytecode-policy--root))
                          (re-search-forward (concat "^[ \t]*(defun " (regexp-quote (symbol-name name)) " "))
                          (goto-char (match-beginning 0))
                          (read (current-buffer)))))
              (prin1 body (current-buffer)))
            (insert "\n(defun nemacs-package-bytecode-policy--other () 9)\n"))
          (should (nelisp-bootstrap--compile-package
                   file (concat "src/" member) owners))
          (load elc nil t t)
          (should-not (byte-code-function-p (symbol-function name)))
          (should (byte-code-function-p (symbol-function other)))
          (when (eq name 'buffer-line-statistics)
            (with-temp-buffer
              (insert "a\nbb\n")
              (narrow-to-region 1 2)
              (should (equal (buffer-line-statistics) '(2 2 1.5)))))
          (when (eq name 'files--current-column)
            (with-temp-buffer
              (insert "alpha beta\n")
              (goto-char 9)
              (should (= (files--current-column) 8))))
          (when (eq name 'emacs-buffer-builtins--run-change-hook)
            (let* ((calls nil)
                   (inhibit-modification-hooks nil)
                   (nemacs-package-bytecode-policy--hook
                    (list (lambda (&rest args)
                            (should inhibit-modification-hooks)
                            (push args calls)))))
              (funcall name 'nemacs-package-bytecode-policy--hook 1 2)
              (let ((inhibit-modification-hooks t))
                (funcall name 'nemacs-package-bytecode-policy--hook 3 4))
              (should (equal calls '((1 2)))))))
      (if old (fset name old) (fmakunbound name))
      (fmakunbound other)
      (delete-file file)
      (when (file-exists-p elc) (delete-file elc)))))

(ert-deftest nemacs-package-bytecode-policy/column-provider-keeps-source ()
  (nemacs-package-bytecode-policy--assert-source-provider 'files--current-column))

(ert-deftest nemacs-package-bytecode-policy/truename-provider-keeps-source ()
  (nemacs-package-bytecode-policy--assert-source-provider 'files--truename-existing-local))

(ert-deftest nemacs-package-bytecode-policy/change-hook-provider-keeps-source ()
  (nemacs-package-bytecode-policy--assert-source-provider
   'emacs-buffer-builtins--run-change-hook "emacs-buffer-builtins.el"))

(ert-deftest nemacs-package-bytecode-policy/native-caller-keeps-existing-bytecode-callee ()
  (let* ((file (make-temp-file "nemacs-existing-callee-" nil ".el"))
         (elc (concat file "c"))
         (caller 'nemacs-package-bytecode-policy--native-caller)
         (callee 'nemacs-package-bytecode-policy--existing-callee)
         (owners (make-hash-table :test #'eq))
         (callees (make-hash-table :test #'eq)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defun nemacs-package-bytecode-policy--existing-callee () 7)\n"
                    "(defun nemacs-package-bytecode-policy--native-caller ()\n"
                    "  (nemacs-package-bytecode-policy--existing-callee))\n"))
          (puthash caller t owners)
          (puthash callee t callees)
          (dolist (preserve-bytecode '(nil t))
            (let ((nelisp-bootstrap--previously-compiled-package-functions
                   (when preserve-bytecode
                     `(("src/emacs-buffer-builtins.el" ,callee)))))
              (should (nelisp-bootstrap--compile-package
                       file "src/emacs-buffer-builtins.el" (cons owners callees))))
            (load elc nil t t)
            (should-not (byte-code-function-p (symbol-function caller)))
            ;; A native caller alone is not admission for its callee.
            (should (byte-code-function-p (symbol-function callee)))
            (should (= (funcall caller) 7))))
      (fmakunbound caller)
      (fmakunbound callee)
      (delete-file file)
      (when (file-exists-p elc) (delete-file elc)))))

(ert-deftest nemacs-package-bytecode-policy/statistics-provider-keeps-source ()
  (nemacs-package-bytecode-policy--assert-source-provider
   'buffer-line-statistics "emacs-cc-fns-1.el"))

(ert-deftest nemacs-package-bytecode-policy/jobctrl-provider-keeps-source ()
  (nemacs-package-bytecode-policy--assert-source-provider
   'install-jobctrl-handlers "emacs-fns.el"))

(provide 'nemacs-package-bytecode-policy-test)

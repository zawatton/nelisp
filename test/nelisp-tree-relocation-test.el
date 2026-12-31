;;; nelisp-tree-relocation-test.el --- A shipped reader finds its own tree -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The reader records absolute paths of the checkout it was built in.  These
;; tests evaluate the prelude's relocation definitions, and check that the
;; build records the root and calls them.

;;; Code:

(require 'ert)
(require 'cl-lib)

(defconst nelisp-tree-relocation-test--root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name)))))

(defconst nelisp-tree-relocation-test--names
  '(nelisp--build-tree-root nelisp--tree-root nelisp--tree-sidecar
    nelisp--locate-tree-root
    nelisp--tree-prefix-p nelisp--tree-path
    nelisp--relocate-tree))

(defun nelisp-tree-relocation-test--define ()
  "Evaluate the relocation definitions of the standalone prelude."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "scripts/nelisp-stdlib-prelude.el"
                       nelisp-tree-relocation-test--root))
    (dolist (name nelisp-tree-relocation-test--names)
      (goto-char (point-min))
      (unless (re-search-forward
               (format "^(def\\(?:un\\|var\\) %s[ \n]" name) nil t)
        (ert-fail (format "prelude does not define %s" name)))
      (goto-char (match-beginning 0))
      (eval (read (current-buffer)) t))))

(defmacro nelisp-tree-relocation-test--with-trees (&rest body)
  "Run BODY with `build' (absent) and `package' (present) tree roots."
  (declare (indent 0))
  `(let* ((temp (file-name-as-directory (make-temp-file "nelisp reloc " t)))
          (build (concat temp "build/"))
          (package (concat temp "pack age/"))
          (invocation-directory (concat package "bin/"))
          (system-type 'windows-nt)
          (process-environment (cons "NELISP_HOME" process-environment))
          (load-path load-path))
     (unwind-protect
         (progn
           (dolist (dir '("bin" "lisp" "vendor"))
             (make-directory (concat package dir) t))
           (nelisp-tree-relocation-test--define)
           ,@body)
       (delete-directory temp t))))

(ert-deftest nelisp-tree-relocation-moves-recorded-paths ()
  (nelisp-tree-relocation-test--with-trees
    (defvar nelisp-standalone--backquote-file)
    (defvar nelisp-boot-library-sources)
    (defvar nelisp--vendor-bytecode-map)
    (defvar nelisp--lh-parked)
    (let ((nelisp-standalone--backquote-file (concat build "vendor/b.el"))
          (nelisp-boot-library-sources
           (list (list "help" (concat build "vendor/help.el") "src")))
          (nelisp--vendor-bytecode-map
           (list (list "c.el" "hash" (concat build "target/c.eld") "hash2")))
          (load-history (list (list (concat build "lisp/a.el"))))
          (nelisp--lh-parked (list (list (concat build "lisp/p.el")))))
      (setq load-path (list (concat build "lisp") (concat build "vendor")
                            (concat build "vendor/emacs-test") "/elsewhere")
            nelisp--build-tree-root build
            nelisp--tree-root build)
      (nelisp--relocate-tree)
      (should (equal load-path (list (concat package "lisp")
                                     (concat package "vendor") "/elsewhere")))
      (should (equal nelisp-standalone--backquote-file
                     (concat package "vendor/b.el")))
      (should (equal (nth 1 (car nelisp-boot-library-sources))
                     (concat package "vendor/help.el")))
      (should (equal (nth 2 (car nelisp--vendor-bytecode-map))
                     (concat package "target/c.eld")))
      (should (equal (car (car load-history)) (concat package "lisp/a.el")))
      (should (equal (car (car nelisp--lh-parked))
                     (concat package "lisp/p.el")))
      (should (equal nelisp--tree-root package)))))

(ert-deftest nelisp-tree-relocation-runs-before-late-prelude-functions ()
  "The first call precedes `string-prefix-p' and `string=' in the prelude."
  (nelisp-tree-relocation-test--with-trees
    (defvar nelisp-standalone--backquote-file)
    (let ((nelisp-standalone--backquote-file (concat build "vendor/b.el")))
      (setq load-path (list (concat build "lisp"))
            nelisp--build-tree-root build
            nelisp--tree-root build)
      (cl-letf (((symbol-function 'string-prefix-p) nil)
                ((symbol-function 'string=) nil))
        (nelisp--relocate-tree))
      (should (equal load-path (list (concat package "lisp")))))))

(ert-deftest nelisp-tree-relocation-windows-prefers-package-to-build-tree ()
  (nelisp-tree-relocation-test--with-trees
    (make-directory (concat build "lisp") t)
    (dolist (home (list nil package))
      (setenv "NELISP_HOME" home)
      (setq load-path (list (concat build "lisp"))
            nelisp--build-tree-root build
            nelisp--tree-root build)
      (nelisp--relocate-tree)
      (should (equal nelisp--tree-root package))
      (should (equal load-path (list (concat package "lisp")))))))

(ert-deftest nelisp-tree-relocation-linux-keeps-an-existing-build-tree ()
  (nelisp-tree-relocation-test--with-trees
    (let ((system-type 'gnu/linux))
      (make-directory (concat build "lisp") t)
      (setq load-path (list (concat build "lisp"))
            nelisp--build-tree-root build
            nelisp--tree-root build)
      (let ((before load-path))
        (nelisp--relocate-tree)
        (should (eq load-path before))
        (should (equal load-path (list (concat build "lisp"))))))))

(ert-deftest nelisp-tree-relocation-follows-a-moved-image ()
  (nelisp-tree-relocation-test--with-trees
    (let ((first (concat temp "first/")))
      (setq load-path (list (concat first "lisp"))
            nelisp--build-tree-root build
            nelisp--tree-root first)
      (nelisp--relocate-tree)
      (should (equal load-path (list (concat package "lisp")))))))

(ert-deftest nelisp-tree-relocation-is-recorded-by-the-build ()
  (add-to-list 'load-path (expand-file-name "lisp" nelisp-tree-relocation-test--root))
  (add-to-list 'load-path (expand-file-name "src" nelisp-tree-relocation-test--root))
  (add-to-list 'load-path (expand-file-name "scripts" nelisp-tree-relocation-test--root))
  (require 'nelisp-standalone-build)
  (let ((source (nelisp-standalone--load-path-src t t)))
    (should (string-search
             (format "(setq nelisp--build-tree-root %S)"
                     (file-name-as-directory
                      (expand-file-name nelisp-standalone--repo-root)))
             source))
    (should (string-search "(nelisp--relocate-tree)" source))))

;; A program may be used from a place without a tree of its own; the file
;; EXECUTABLE.home beside it names the tree, and wins over the parent directory.
(ert-deftest nelisp-tree-relocation-sidecar-names-the-tree ()
  (nelisp-tree-relocation-test--with-trees
    (let ((other (concat temp "ot her/")) (invocation-name "nelisp.exe"))
      (make-directory (concat other "lisp") t)
      (setq nelisp--build-tree-root build)
      (cl-letf (((symbol-function 'nelisp--syscall-read-file)
                 (lambda (file)
                   (and (file-exists-p file)
                        (with-temp-buffer
                          (insert-file-contents-literally file)
                          (buffer-string))))))
        (should (equal (nelisp--locate-tree-root) package))
        (let ((system-type 'gnu/linux))
          (write-region (concat (directory-file-name other) "\r\n") nil
                        (concat package "bin/nelisp.exe.home") nil 'silent))
        (should (equal (nelisp--locate-tree-root) other))
        ;; A named directory without a Lisp tree is not used.
        (let ((system-type 'gnu/linux))
          (write-region (concat temp "gone\n") nil
                        (concat package "bin/nelisp.exe.home") nil 'silent))
        (should (equal (nelisp--locate-tree-root) package))))))

(provide 'nelisp-tree-relocation-test)
;;; nelisp-tree-relocation-test.el ends here

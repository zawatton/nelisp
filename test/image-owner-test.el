;;; image-owner-test.el --- tests for tools/ai/image-owner.el -*- lexical-binding: t -*-

(require 'ert)

(defconst image-owner-test--root
  (file-name-directory (directory-file-name (file-name-directory (or load-file-name buffer-file-name)))))

;; With no arguments left, loading the tool defines it and runs nothing.
(let ((command-line-args-left nil))
  (load (expand-file-name "tools/ai/image-owner.el" image-owner-test--root) nil t))

(defconst image-owner-test--source
  ";; (defun probe (x) comment)
\(defvar doc \"(defun probe (x) string)\")
\(unless (fboundp 'probe)
  (defun probe (x) \"Doc of probe.\" (1+ x)))
\(if (featurep 'thing)
    (defalias 'probe #'car)
  (fset 'probe (lambda (x) (2+ x))))
\(cond ((bound-and-true-p old) (defmacro probe (x) x)))
\(eval-when-compile (when nil (defsubst probe (x) x)))
\(defun probe-other (x) x)
")

(defmacro image-owner-test--with-tree (file &rest body)
  "Run BODY with FILE bound to the test source in a fresh tree `root'."
  (declare (indent 1))
  `(let* ((root (file-name-as-directory (make-temp-file "image-owner-test." t)))
          (,file (expand-file-name "lisp/a.el" root)))
     (unwind-protect
         (progn (make-directory (expand-file-name "lisp" root))
                (with-temp-file ,file (insert image-owner-test--source))
                ,@body)
       (delete-directory root t))))

(ert-deftest image-owner-definitions-and-guards ()
  (image-owner-test--with-tree file
    (ignore file)
    (should (equal (mapcar (lambda (d) (list (plist-get d :line) (plist-get d :kind) (plist-get d :guards)))
                           (image-owner--definitions root 'probe))
                   '((4 "defun" ("unless (fboundp 'probe)"))
                     (6 "defalias" ("if (featurep 'thing)"))
                     (7 "fset" ("if not (featurep 'thing)"))
                     (8 "defmacro" ("cond (bound-and-true-p old)"))
                     (9 "defsubst" ("eval-when-compile" "when nil")))))))

(ert-deftest image-owner-evidence-can-fail ()
  (image-owner-test--with-tree file
    (let ((first (car (image-owner--definitions root 'probe))))
      (should (equal (image-owner--evidence root (list :source "((x) (1+ x))") first) '(1 . "equal body")))
      ;; A body that differs is not evidence.
      (should-not (image-owner--evidence root (list :source "((x) (1- x))") first))
      (should (equal (car (image-owner--evidence root (list :doc "Doc of probe.") first)) 4))
      (should-not (image-owner--evidence root (list :doc "Another doc line.") first))
      ;; Load history of another file is not evidence, of this file it is.
      (should-not (image-owner--evidence root (list :file (concat root "lisp/b.elc")) first))
      (should (equal (car (image-owner--evidence
                           root (list :file (concat root "build/nemacs-bootstrap.el.bytecode/lisp/a.elc")) first))
                     3))
      (should (equal (plist-get (cdar (image-owner--best
                                       root (list :source "((x) (1+ x))" :file file)
                                       (image-owner--definitions root 'probe)))
                                :line)
                     4)))))

(ert-deftest image-owner-live-image ()
  (let ((default-directory image-owner-test--root))
    (skip-unless (and (file-exists-p "build/nemacs-runtime.dump")
                      (or (file-exists-p "target/nelisp-dynamic") (file-exists-p "target/nelisp"))))
    (let ((run (lambda (name)
                 (with-temp-buffer
                   (should (eq 0 (call-process (expand-file-name invocation-name invocation-directory)
                                               nil t nil "--batch" "-Q" "-l" "tools/ai/image-owner.el" name)))
                   (buffer-string)))))
      (let ((out (funcall run "kill-new")))
        (should (string-match-p "in the image: vendor/emacs-lisp/simple\\.el:[0-9]+" out))
        (should (string-match-p "emacs-edit-builtins\\.el:[0-9]+ defun  guard: when" out))
        (should (string-match-p "native row: id [0-9]+, symbol nc_[0-9]+" out)))
      (should (string-match-p "runs as: builtin" (funcall run "car")))
      (should (string-match-p "is not defined in the image" (funcall run "image-owner-test-no-such-name"))))))

;;; image-owner-test.el ends here

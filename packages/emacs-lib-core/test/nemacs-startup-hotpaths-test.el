;;; nemacs-startup-hotpaths-test.el --- startup hot path equivalence -*- lexical-binding: t; -*-
(require 'ert)
(require 'emacs-minibuffer-builtins)

(ert-deftest nemacs-hotpaths-completion-list-fast-path ()
  (let ((l '("foo" "foobar" "bar" baz ("fox" . 1) nil)))
    (should (equal (all-completions "fo" l) '("foo" "foobar" "fox")))
    (should (equal (try-completion "fo" l) "fo"))
    (should (equal (all-completions "ba" l) '("bar" "baz")))
    (should (eq (try-completion "foo" '("foo")) t))
    (should (null (try-completion "zz" l)))
    (should (equal (all-completions "ni" l) '("nil")))
    (should (equal (all-completions "fo" l (lambda (x) (consp x))) '("fox")))))

(ert-deftest nemacs-hotpaths-completion-ignore-case-unchanged ()
  (let ((completion-ignore-case t))
    (should (equal (all-completions "FO" '("foo" "Fox")) '("foo" "Fox"))))
  (let ((completion-regexp-list '("r\\'")))
    (should (equal (all-completions "fo" '("foo" "foor")) '("foor")))))


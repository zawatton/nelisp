;;; nelisp-darwin-abi-test.el --- Compare the macOS and Linux tables with headers  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; test/fixtures/darwin-abi-table.txt was printed by clang from Apple's
;; published headers (the copy in the Python package ziglang 0.17.1, directory
;; lib/libc/include/any-darwin-any); see darwin-abi-table.c for the command.
;; On a Mac, or with NELISP_DARWIN_HEADERS set to such a directory, the test
;; prints it again and compares.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nelisp-darwin-abi)

(defconst nelisp-darwin-abi-test--fixtures
  (expand-file-name "fixtures/" (file-name-directory
                                 (or load-file-name buffer-file-name)))
  "Directory with the C source and its output.")

(defun nelisp-darwin-abi-test--parse ()
  "Read the rows of the current buffer into an alist (SYMBOL . VALUE)."
  (goto-char (point-min))
  (let ((rows nil))
    (while (re-search-forward "^\\(?:.*@ABI \\)?\\([A-Za-z_][^ \n]*\\) \\(-?[0-9]+\\)$" nil t)
      (push (cons (intern (match-string 1)) (string-to-number (match-string 2)))
            rows))
    (nreverse rows)))

(defun nelisp-darwin-abi-test--compile (compiler &rest args)
  "Return the rows that COMPILER with ARGS prints from the C source."
  (with-temp-buffer
    (let ((status (apply #'call-process compiler nil '(t nil) nil
                         (append args
                                 (list "-S" "-o" "-"
                                       (concat nelisp-darwin-abi-test--fixtures
                                               "darwin-abi-table.c"))))))
      (unless (eql status 0) (ert-fail (list compiler args status))))
    ;; Assembler comments start with several characters.
    (goto-char (point-min))
    (keep-lines "@ABI ")
    (nelisp-darwin-abi-test--parse)))

(defun nelisp-darwin-abi-test--fixture ()
  "Return the rows of the checked-in table."
  (with-temp-buffer
    (insert-file-contents (concat nelisp-darwin-abi-test--fixtures
                                  "darwin-abi-table.txt"))
    (nelisp-darwin-abi-test--parse)))

(defun nelisp-darwin-abi-test--check (column rows)
  "Compare COLUMN (1 or 2) of the Lisp tables with ROWS; both must cover all."
  (let ((mine (append nelisp-darwin-abi-table nelisp-darwin-abi-errno-table))
        (checked 0))
    (dolist (row mine)
      (when (nth column row)
        (let ((theirs (assq (car row) rows)))
          (should (equal (cons (car row) (cdr theirs))
                         (cons (car row) (nth column row))))
          (cl-incf checked))))
    (should (= checked (length (cl-remove-if-not
                                (lambda (row) (nth column (assq (car row) mine)))
                                rows))))
    checked))

(ert-deftest nelisp-darwin-abi-equals-apple-headers ()
  "Every macOS value is what Apple's headers say."
  (should (< 250 (nelisp-darwin-abi-test--check
                  1 (nelisp-darwin-abi-test--fixture)))))

(ert-deftest nelisp-darwin-abi-fixture-is-current ()
  "The checked-in table is what the C source prints."
  (let ((headers (getenv "NELISP_DARWIN_HEADERS")))
    (unless (or headers (eq system-type 'darwin))
      (ert-skip "needs Apple's headers"))
    (should (equal (nelisp-darwin-abi-test--fixture)
                   (apply #'nelisp-darwin-abi-test--compile
                          (or (executable-find "clang") (ert-skip "no clang"))
                          "-target" "arm64-apple-macos12"
                          (and headers (list "-nostdlibinc" "-isystem"
                                             headers)))))))

(ert-deftest nelisp-darwin-abi-equals-linux-headers ()
  "Every Linux value is what the headers of this machine say."
  (unless (and (eq system-type 'gnu/linux)
               (string-prefix-p "x86_64" system-configuration))
    (ert-skip "needs Linux x86-64"))
  (let ((rows (nelisp-darwin-abi-test--compile
               ;; GCC's %c refuses constants above 2^31.
               (or (executable-find "clang") (ert-skip "no clang")))))
    ;; The C library numbers F_GETLK and so on as the kernel does on x86-64.
    (should (< 230 (nelisp-darwin-abi-test--check 2 rows)))))

(ert-deftest nelisp-darwin-abi-other-errors-agree ()
  "The errno numbers up to 34 that the table omits are equal on both."
  (let ((theirs (mapcar #'cdr nelisp-darwin-abi-errno-table)))
    (should (equal (cl-remove-if (lambda (row) (> (car row) 34)) theirs)
                   '((11 35))))
    ;; One macOS number has one translation.
    (should (= (length theirs)
               (length (cl-remove-duplicates (mapcar #'car theirs)))))))

(provide 'nelisp-darwin-abi-test)

;;; nelisp-darwin-abi-test.el ends here

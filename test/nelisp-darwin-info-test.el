;;; nelisp-darwin-info-test.el --- macOS process and system queries against headers  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The offsets of emacs-darwin-info.el and the signal names of macOS, compared
;; with Apple's headers.  Set NELISP_DARWIN_HEADERS as for
;; nelisp-darwin-abi-test.el to compare with the headers themselves.

;;; Code:

(require 'ert)

(defconst nelisp-darwin-info-test--root
  (expand-file-name "../" (file-name-directory
                           (or load-file-name buffer-file-name))))

(dolist (dir '("packages/emacs-lib-core/src" "packages/nl-ffi/src"))
  (add-to-list 'load-path (expand-file-name dir nelisp-darwin-info-test--root)))

(require 'emacs-darwin-info)

(defun nelisp-darwin-info-test--fixture ()
  "Return the rows of darwin-proc-table.txt."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "test/fixtures/darwin-proc-table.txt"
                       nelisp-darwin-info-test--root))
    (let ((rows nil))
      (while (re-search-forward "^\\([^ \n]+\\) \\([0-9]+\\)$" nil t)
        (push (cons (intern (match-string 1)) (string-to-number (match-string 2)))
              rows))
      (nreverse rows))))

(defun nelisp-darwin-info-test--headers ()
  "Return the headers' directory or skip."
  (let ((dir (getenv "NELISP_DARWIN_HEADERS")))
    (unless (and dir (file-directory-p dir)) (ert-skip "needs Apple's headers"))
    dir))

(ert-deftest nelisp-darwin-info-offsets-are-the-table ()
  (should (equal emacs-darwin-info--abi (nelisp-darwin-info-test--fixture))))

(ert-deftest nelisp-darwin-info-table-is-apples ()
  (let ((dir (nelisp-darwin-info-test--headers))
        (clang (or (executable-find "clang") (ert-skip "needs clang"))))
    (with-temp-buffer
      (should (eql 0 (call-process
                      clang nil '(t nil) nil
                      "-target" "arm64-apple-macos12" "-fno-integrated-as"
                      "-isystem" dir "-S" "-o" "-"
                      (expand-file-name "test/fixtures/darwin-proc-table.c"
                                        nelisp-darwin-info-test--root))))
      (goto-char (point-min))
      (let ((rows nil))
        (while (re-search-forward "@ABI \\([^ \n]+\\) \\([0-9]+\\)$" nil t)
          (push (cons (intern (match-string 1))
                      (string-to-number (match-string 2)))
                rows))
        (should (equal (nreverse rows) (nelisp-darwin-info-test--fixture)))))))

(ert-deftest nelisp-darwin-info-signal-names-are-apples ()
  (let ((dir (nelisp-darwin-info-test--headers))
        (names (make-vector 32 nil)))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "sys/signal.h" dir))
      (while (re-search-forward
              "^#define[ \t]+SIG\\([A-Z0-9]+\\)[ \t]+\\([0-9]+\\)\\b" nil t)
        (let ((name (match-string 1))
              (number (string-to-number (match-string 2))))
          ;; The first name of a number wins, as SIGABRT over SIGIOT.
          ;; SIGPOLL stands in for SIGEMT only under strict POSIX.
          (when (and (< 0 number 32) (not (aref names number))
                     (not (equal name "POLL")))
            (aset names number name)))))
    (aset names 0 "EXIT")
    (require 'emacs-cc-signal-names-1)
    (should (equal (emacs-cc-signal-names-1--darwin)
                   (nreverse (append names nil))))))

(provide 'nelisp-darwin-info-test)
;;; nelisp-darwin-info-test.el ends here

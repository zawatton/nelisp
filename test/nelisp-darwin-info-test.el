;;; nelisp-darwin-info-test.el --- macOS process and system queries against headers  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The offsets of emacs-darwin-info.el and the signal names of macOS, compared
;; with Apple's headers.  Set NELISP_DARWIN_HEADERS as for
;; nelisp-darwin-abi-test.el to compare with the headers themselves.

;;; Code:

(require 'ert)
(require 'cl-lib)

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

;; The terminal's name and the processor count, with the sysctl stubbed.

(ert-deftest nelisp-darwin-info-ttyname-from-device ()
  ;; makedev(3) of macOS: the major number is the top byte.
  (should (equal (emacs-darwin-info--ttyname (logior (ash 16 24) 3)) "ttys003"))
  (should (equal (emacs-darwin-info--ttyname (logior (ash 16 24) 1234))
                 "ttys1234"))
  (should (equal (emacs-darwin-info--ttyname 0) "console"))
  ;; NODEV is -1; other majors are not named.
  (should-not (emacs-darwin-info--ttyname -1))
  (should-not (emacs-darwin-info--ttyname (ash 4 24))))

(ert-deftest nelisp-darwin-info-attributes-name-the-terminal ()
  (cl-letf (((symbol-function 'emacs-darwin-info--kinfo)
             (lambda (_pid)
               (list (cons 'uid 0) (cons 'gid 0) (cons 'comm "sh")
                     (cons 'stat 2) (cons 'ppid 1) (cons 'pgrp 7)
                     (cons 'tpgid 7) (cons 'nice 0)
                     (cons 'tdev (logior (ash 16 24) 2))
                     (cons 'start (cons 0 1000000)))))
            ((symbol-function 'emacs-darwin-info--path) #'ignore)
            ((symbol-function 'emacs-darwin-info--usage) #'ignore)
            ((symbol-function 'emacs-darwin-info--task) #'ignore)
            ((symbol-function 'emacs-darwin-info--command) #'ignore))
    (should (equal (cdr (assq 'ttname (emacs-darwin-info-attributes 7)))
                   "ttys002"))))

(defun nelisp-darwin-info-test--prelude-function (name)
  "Return the prelude's definition of NAME, evaluated as a closure."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "scripts/nelisp-stdlib-prelude.el"
                       nelisp-darwin-info-test--root))
    (re-search-forward (format "^ *(defun %s " (regexp-quote (symbol-name name))))
    (goto-char (match-beginning 0))
    (let ((form (read (current-buffer))))
      (eval (cons 'lambda (cddr form)) t))))

(ert-deftest nelisp-darwin-info-processors-without-proc ()
  (let ((count (nelisp-darwin-info-test--prelude-function
                'nelisp--num-processors-cpuinfo))
        (asked nil))
    (cl-letf (((symbol-function 'nelisp--syscall-read-file) #'ignore)
              ((symbol-function 'emacs-darwin-info--number)
               (lambda (name) (setq asked name) 8)))
      (let ((system-type 'darwin))
        (should (eql (funcall count) 8))
        (should (equal asked "hw.logicalcpu")))
      (let ((system-type 'gnu/linux))
        (should-not (funcall count))))
    ;; With /proc the file is counted and no sysctl is asked.
    (cl-letf (((symbol-function 'nelisp--syscall-read-file)
               (lambda (_file) "processor\t: 0\nprocessor\t: 1\n"))
              ((symbol-function 'emacs-darwin-info--number)
               (lambda (_name) (error "not on Linux"))))
      (should (eql (funcall count) 2)))))

(provide 'nelisp-darwin-info-test)
;;; nelisp-darwin-info-test.el ends here

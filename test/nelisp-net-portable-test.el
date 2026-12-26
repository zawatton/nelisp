;;; nelisp-net-portable-test.el --- one socket layer for all targets -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Source checks that networking does not depend on Linux: the Lisp side
;; names operations of `nelisp-portable-syscall' and never a system call
;; number, and each target's `nl_os_net_call' uses its own system's calls.
;; Windows itself is run by tools/net-wine-loopback.sh.

;;; Code:

(setq load-prefer-newer t)

(require 'ert)
(require 'nelisp-test-fresh-emacs)
(require 'cl-lib)

(defconst nelisp-net-portable-test--root
  (expand-file-name ".." (file-name-directory
                          (or load-file-name buffer-file-name))))

(dolist (dir '("lisp" "src" "scripts"))
  (add-to-list 'load-path
               (expand-file-name dir nelisp-net-portable-test--root)))

(require 'nelisp-standalone-build)

(defconst nelisp-net-portable-test--files
  '("packages/nelisp-process-adapter/src/nelisp-process-adapter.el"
    "packages/emacs-lib-core/src/emacs-tls-ffi.el"
    "packages/emacs-lib-core/src/emacs-cc-gnutls-1.el")
  "The Lisp files that network processes run.")

(defun nelisp-net-portable-test--forms (file)
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name file nelisp-net-portable-test--root))
    (let ((forms nil))
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (unless (eq (car-safe form) 'declare-function)
                (push form forms))))
        (end-of-file (nreverse forms))))))

(defun nelisp-net-portable-test--calls (tree function)
  "Return every list in TREE whose car is FUNCTION."
  (let ((found nil) (stack (list tree)))
    (while stack
      (let ((item (pop stack)))
        (while (consp item)
          (when (eq (car item) function) (push item found))
          (when (consp (car item)) (push (car item) stack))
          (setq item (cdr item)))
        (when (vectorp item) (setq stack (append item stack)))))
    found))

(defun nelisp-net-portable-test--seam (target)
  "Return the socket forms of TARGET."
  (cl-letf (((symbol-function 'nelisp-standalone-arena-rewrite-target)
             (lambda () target)))
    (nelisp-standalone--net-seam-forms)))

(ert-deftest nelisp-net-portable-lisp-has-no-system-call-number ()
  (dolist (file nelisp-net-portable-test--files)
    (let ((forms (nelisp-net-portable-test--forms file)))
      (should (> (length forms) 10))
      (dolist (raw '(syscall-direct nelisp--syscall-direct))
        (should-not (nelisp-net-portable-test--calls forms raw))
        ;; Nor through `funcall'.
        (should-not (memq raw (mapcar #'cadr
                                      (nelisp-net-portable-test--calls
                                       forms 'function))))))))

(ert-deftest nelisp-net-portable-lisp-names-known-operations ()
  "Every operation the Lisp side names is one that every target has."
  (let ((names nil))
    (dolist (file nelisp-net-portable-test--files)
      (let ((forms (nelisp-net-portable-test--forms file)))
        (dolist (function '(nelisp-net--os nelisp-portable-syscall))
          (dolist (call (nelisp-net-portable-test--calls forms function))
            (when (stringp (nth 1 call)) (push (nth 1 call) names))))))
    (setq names (delete-dups names))
    (should (> (length names) 10))
    (dolist (name names)
      (should (member name nelisp-standalone--net-op-names)))))

(ert-deftest nelisp-net-portable-every-target-has-every-operation ()
  (dolist (target '(linux-x86_64 linux-aarch64 macos-aarch64 windows-x86_64))
    (let* ((seam (nelisp-net-portable-test--seam target))
           (call (assq 'nl_os_net_call (mapcar #'cdr seam)))
           (tests (mapcar (lambda (form) (nth 2 form))
                          (cl-remove-if-not
                           (lambda (form) (eq (nth 1 form) 'op))
                           (nelisp-net-portable-test--calls call '=)))))
      (should (equal (sort (copy-sequence tests) #'<)
                     (number-sequence
                      0 (1- (length nelisp-standalone--net-op-names))))))))

(ert-deftest nelisp-net-portable-windows-uses-winsock-only ()
  (let* ((seam (nelisp-net-portable-test--seam 'windows-x86_64))
         (externs (delete-dups
                   (mapcar (lambda (call) (symbol-name (nth 1 call)))
                           (nelisp-net-portable-test--calls seam 'extern-call))))
         (imported (apply #'append
                          (mapcar #'cdr
                                  nelisp-standalone--windows-reader-imports))))
    (should-not (nelisp-net-portable-test--calls seam 'syscall-direct))
    (should (> (length externs) 10))
    (dolist (name externs)
      (should (member name imported)))))

(ert-deftest nelisp-net-portable-macos-uses-bsd-numbers-only ()
  (let ((numbers (mapcar #'cadr
                         (nelisp-net-portable-test--calls
                          (nelisp-net-portable-test--seam 'macos-aarch64)
                          'syscall-direct))))
    (should (> (length numbers) 15))
    ;; <sys/syscall.h>: socket connect bind listen accept close shutdown
    ;; sendto recvfrom setsockopt getsockopt getsockname getpeername poll
    ;; fcntl mmap munmap
    (dolist (number numbers)
      (should (memql number '(97 98 104 106 30 6 134 133 29 105 118 32 31
                              230 92 197 73))))))

(provide 'nelisp-net-portable-test)
;;; nelisp-net-portable-test.el ends here

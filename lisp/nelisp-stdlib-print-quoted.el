;;; nelisp-stdlib-print-quoted.el --- GNU quoted-printing startup declaration -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-bytecode-compiler-input-dialect)
(defvar nelisp-stdlib-print-quoted--owners
  (mapcar (lambda (name) (cons name (symbol-function name)))
          '(nelisp-bytecode-compiler-input-dialect set-default boundp symbol-function)))
;;;###autoload
(defun nelisp-stdlib-print-quoted-install ()
  "Declare GNU's true quoted-printing default and preserve existing values.
The genuine cl-print consumer owns its abbreviation semantics."
  (dolist (owner nelisp-stdlib-print-quoted--owners)
    (unless (eq (cdr owner) (symbol-function (car owner)))
      (error "Print-quoted startup owner changed: %S" (car owner))))
  (let ((evidence (nelisp-bytecode-compiler-input-dialect)))
    (unless (and (eq (plist-get evidence :status) 'pinned)
                 (equal (plist-get evidence :dialect) "GNU Emacs 31.1"))
      (error "Print-quoted startup requires verified GNU31 dialect"))
    (if (not (eq (plist-get evidence :runtime-evidence) 'standalone-build-verified))
        (if (boundp 'print-quoted) 'preserved
          (error "GNU print-quoted owner unavailable"))
      (if (boundp 'print-quoted) 'preserved
        ;; The common prelude has already declared it special.
        (set-default 'print-quoted t)
        'installed))))
(provide 'nelisp-stdlib-print-quoted)

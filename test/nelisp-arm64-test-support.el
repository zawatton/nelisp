;;; nelisp-arm64-test-support.el --- Find and use the AArch64 test tools  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The GNU cross tools and qemu are for tests only; no build uses them.
;; Debian and Ubuntu ship them in gcc-aarch64-linux-gnu and qemu-user-static.
;; Tests skip without them, unless NELISP_REQUIRE_AARCH64 is set.

;;; Code:

(require 'ert)

(defconst nelisp-arm64-test-host-p
  (and (eq system-type 'gnu/linux)
       (string-prefix-p "aarch64" system-configuration))
  "Non-nil when AArch64 Linux programs run here without an emulator.")

(defconst nelisp-arm64-test-qemu
  (or (executable-find "qemu-aarch64")
      (executable-find "qemu-aarch64-static")
      (let ((local (expand-file-name "~/bin/qemu-aarch64")))
        (and (file-executable-p local) local)))
  "User-mode AArch64 emulator, or nil.")

(defun nelisp-arm64-test-tool (name)
  "Return the AArch64 GNU binutils program NAME, or nil."
  (or (executable-find (concat "aarch64-linux-gnu-" name))
      (and nelisp-arm64-test-host-p (executable-find name))))

(defun nelisp-arm64-test-need (tool what)
  "Return TOOL; skip, or fail under NELISP_REQUIRE_AARCH64, when it is nil.
WHAT names it in the message."
  (cond (tool)
        ((getenv "NELISP_REQUIRE_AARCH64") (ert-fail (concat "no " what)))
        (t (ert-skip (concat "no " what)))))

(defun nelisp-arm64-test-run (file &rest args)
  "Run the AArch64 Linux program FILE with ARGS and return (STATUS . OUTPUT).
STATUS is the exit code or, after a signal, its description.  OUTPUT is a
unibyte string with stdout only."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let* ((coding-system-for-read 'no-conversion)
           (status
            (if nelisp-arm64-test-host-p
                (apply #'call-process file nil '(t nil) nil args)
              (apply #'call-process
                     (nelisp-arm64-test-need nelisp-arm64-test-qemu
                                             "qemu-aarch64")
                     nil '(t nil) nil file args))))
      (cons status (buffer-string)))))

(provide 'nelisp-arm64-test-support)

;;; nelisp-arm64-test-support.el ends here

;;; nelisp-ios-sim-emit.el --- iOS Simulator feasibility artifacts  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Emits the executables consumed by scripts/ios-sim-check.sh.  Each one
;; is NeLisp source compiled and linked by NeLisp's own toolchain (no
;; clang or ld): it calls libSystem `write' to print a line and `exit'
;; with a status, both bound by dyld.
;;
;;   dist/ios-simulator/macos-hello   macOS, exit 42
;;   dist/ios-simulator/sim-hello     iOS Simulator, exit 42
;;   dist/ios-simulator/sim-exit7     iOS Simulator, exit 7 (negative check)
;;   dist/ios-simulator/ios-hello     iOS device, structure check only
;;
;; The output is UNSIGNED; ad-hoc sign it on macOS before running.

;;; Code:

(require 'nelisp-aot-compiler)
(require 'nelisp-mach-o-write)
(require 'nelisp-static-linker)

(defvar nelisp-ios-sim-emit-outdir "dist/ios-simulator"
  "Output directory for the artifact set.")

(defun nelisp-ios-sim-emit--program (path platform message status)
  "Write to PATH a PLATFORM executable printing MESSAGE and exiting STATUS."
  (let* ((line (concat message "\n"))
         (nelisp-aot-compiler--os 'darwin)
         (compiled
          (nelisp-aot-compile-to-link-unit
           `(seq (data-blob hello_message ,line rodata)
                 (defun _main ()
                   (seq (extern-call write 1 (data-addr hello_message)
                                     ,(string-bytes line))
                        (extern-call exit ,status)
                        0)))
           :arch 'aarch64 :format 'mach-o)))
    (nelisp-link-units-macho-exec
     path (list (nelisp-link-unit-from-aot "hello.o" compiled))
     "_main" 'aarch64
     (list :imports '("write" "exit") :platform platform))))

(defun nelisp-ios-sim-emit ()
  "Batch entry: write the artifact set."
  (let ((dir (file-name-as-directory nelisp-ios-sim-emit-outdir)))
    (make-directory dir t)
    (nelisp-ios-sim-emit--program
     (concat dir "macos-hello") 'macos "hello from NeLisp on macOS" 42)
    (nelisp-ios-sim-emit--program
     (concat dir "sim-hello") 'ios-simulator
     "hello from NeLisp on the iOS Simulator" 42)
    (nelisp-ios-sim-emit--program
     (concat dir "sim-exit7") 'ios-simulator "NeLisp negative check" 7)
    (nelisp-ios-sim-emit--program
     (concat dir "ios-hello") 'ios "hello from NeLisp on iOS" 42)
    (message "ios-sim: artifact set written under %s" dir)))

(provide 'nelisp-ios-sim-emit)

;;; nelisp-ios-sim-emit.el ends here

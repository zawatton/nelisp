;;; nelisp-macho-image-acceptance.el --- Signed Mach-O files to try on a Mac  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Writes files that scripts/macho-image-acceptance.sh runs on an Apple
;; silicon Mac.  They are signed here, on any host; the script never calls
;; `codesign' to sign.
;;
;;   exit42           the fixed executable form, raw exit system call
;;   imports          calls labs in libSystem, returns 42 from main
;;   libtwice.dylib   exports `twice'; holds a relocated pointer
;;   uses-dylib       calls `twice' through @executable_path

;;; Code:

(require 'nelisp-macos-build)
(require 'nelisp-aot-compiler)
(require 'nelisp-static-linker)
(require 'nelisp-mach-o-codesign)
(require 'nelisp-mach-o-image)

(defvar nelisp-macho-image-acceptance-directory "dist/macho-image-acceptance"
  "Where the files are written.")

(defun nelisp-macho-image-acceptance--unit (name sexp)
  "Compile SEXP for macOS on arm64 into the linker unit NAME."
  (let ((nelisp-aot-compiler--os 'darwin))
    (nelisp-link-unit-from-aot
     name (nelisp-aot-compile-to-link-unit sexp :arch 'aarch64))))

(defun nelisp-macho-image-acceptance-emit ()
  "Write all files."
  (let ((dir (file-name-as-directory
              (expand-file-name nelisp-macho-image-acceptance-directory)))
        (library "@executable_path/libtwice.dylib"))
    (make-directory dir t)
    (nelisp-macos-build-program '(syscall-direct 1 42 0 0 0 0 0)
                                (concat dir "exit42"))
    (nelisp-mach-o-codesign-file (concat dir "exit42"))
    (nelisp-mach-o-link
     (concat dir "imports")
     (list (nelisp-macho-image-acceptance--unit
            "imports" '(defun main () (extern-call labs -42))))
     :entry "main" :imports '((:name "labs")))
    (nelisp-mach-o-link
     (concat dir "libtwice.dylib")
     (list (nelisp-macho-image-acceptance--unit
            "twice" '(defun twice (x) (extern-call labs (+ x x))))
           ;; dyld has to add the slide to this pointer.
           (nelisp-link-unit-make
            "table" (list (cons 'data (make-string 8 0)))
            (list (nelisp-link-symbol "twice_pointer" 0 :section 'data
                                      :type 'object))
            '((:section data :offset 0 :type abs64 :symbol "twice"))))
     :filetype 'dylib :install-name library
     :current-version "1.2.3" :compatibility-version "1.0"
     :exports '("twice" "twice_pointer") :imports '((:name "labs")))
    (nelisp-mach-o-link
     (concat dir "uses-dylib")
     (list (nelisp-macho-image-acceptance--unit
            "uses" '(defun main () (extern-call twice -21))))
     :entry "main"
     :dylibs (list "/usr/lib/libSystem.B.dylib"
                   (list :path library :current "1.2.3" :compatibility "1.0"))
     :imports (list (list :name "twice" :dylib library)))
    (message "macho-image-acceptance: files written under %s" dir)))

(provide 'nelisp-macho-image-acceptance)

;;; nelisp-macho-image-acceptance.el ends here

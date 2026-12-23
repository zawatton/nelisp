;;; nelisp-project-build.el --- Embedded application ELF -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Reuse the unmodified reader driver and content-addressed runtime units.
;; A small native entry adapter supplies --eval plus embedded application
;; source. Application forms are interpreted, not claimed to be AOT compiled.

;;; Code:

(require 'nelisp-standalone-build)

(defun nelisp-project-build-main ()
  "Build using environment paths provided by the project frontend."
  (condition-case err
      (progn
        (nelisp-standalone-build-application
         (getenv "NELISP_PROJECT_SOURCE")
         (getenv "NELISP_PROJECT_ENTRY")
         (getenv "NELISP_PROJECT_OUTPUT")
         (equal (getenv "NELISP_PROJECT_PROFILE") "release")
         (equal (getenv "NELISP_PROJECT_PROFILE") "profile")
         (let ((value (getenv "NELISP_PROJECT_DEBUG_SHA256")))
           (and value (not (equal value "")) value))
         (let ((value (getenv "NELISP_PROJECT_BUILD_CACHE")))
           (and value (not (equal value "")) value)))
        (kill-emacs 0))
    (error (message "nelisp build: %s" (error-message-string err))
           (kill-emacs 1))))

(defconst nelisp-project-build--windows-argv
  '(seq (defun nelisp_project_windows_argv (old)
      (let* ((argc (heap-read-u64 old 0))
             (wide (extern-call VirtualAlloc 0 65536 12288 4))
             (args (extern-call VirtualAlloc 0 (* (+ argc 5) 8) 12288 4)))
        (if (or (= wide 0) (= args 0) (< argc 1))
            (nl_os_alloc_fail)
          (let* ((len (extern-call GetModuleFileNameW 0 wide 32768))
                 (path (extern-call VirtualAlloc 0 (* (+ len 1) 4) 12288 4)))
            (if (or (= len 0) (= len 32768) (= path 0))
                (nl_os_alloc_fail)
              (if (= (extern-call WideCharToMultiByte 65001 0 wide -1 path
                                  (* (+ len 1) 4) 0 0) 0)
                  (nl_os_alloc_fail)
                (seq
                 (extern-call VirtualFree wide 0 32768)
                 (ptr-write-u64 args 0 (+ argc 3))
                 (ptr-write-u64 args 8 path)
                 (ptr-write-u64 args 16 (data-addr nelisp_project_eval))
                 (ptr-write-u64 args 24 (data-addr nelisp_project_source))
                 (ptr-write-u64 args 32 (data-addr nelisp_project_separator))
                 (let ((i 1))
                   (while (< i argc)
                     (ptr-write-u64 args (* (+ i 4) 8) (heap-read-u64 old (* (+ i 1) 8)))
                     (setq i (+ i 1))))
                 (ptr-write-u64 args (* (+ argc 4) 8) 0)
                 args))))))))
  "Prepend the internal boot action, keeping the wide OS argument decoding.")

(defun nelisp-project-build--windows-driver (original)
  "Add the internal application action to the generated Win64 driver."
  (let* ((forms (funcall original))
         (driver (cl-find-if (lambda (form)
                               (and (eq (car-safe form) 'defun)
                                    (eq (cadr form) 'nl_prof_driver)))
                             (cdr forms)))
         (argv (assq 'sp0 (cadr (nth 3 driver)))))
    (unless (equal argv '(sp0 (nl_os_argv_init sp)))
      (error "Win64 reader argument initialization contract changed"))
    (setcar (cdr argv) '(nelisp_project_windows_argv (nl_os_argv_init sp)))
    forms))

(defun nelisp-project-build-windows-runtime (file output)
  "Provision the shared Win64 application runtime."
  (require 'nelisp-project-source)
  (let* ((nelisp-standalone--recompiled nil)
         (source (nelisp-project-source-wrap file "nelisp-project-payload-start"))
         (boot (nelisp-standalone--project-data source))
         (adapter (nelisp-standalone--compile-to-unit
                   "project-windows-entry.o" nelisp-project-build--windows-argv))
         (original (symbol-function 'nelisp-standalone--reader-driver-source))
         (units (cl-letf (((symbol-function 'nelisp-standalone--reader-driver-source)
                           (apply-partially #'nelisp-project-build--windows-driver original)))
                  (nelisp-standalone--with-stackmap-unit (nelisp-standalone--reader-units))))
         (imports (copy-tree (nelisp-standalone--reader-pe-imports))))
    (unless (cl-some (lambda (library) (member "GetModuleFileNameW" (cdr library))) imports)
      (let ((kernel32 (assoc "KERNEL32.dll" imports)))
        (unless kernel32 (error "Missing KERNEL32.dll import group"))
        (push "GetModuleFileNameW" (cdr kernel32))))
    (nelisp-link-units-pe32 output (append units (list adapter boot)) "_start" imports
                           (list :stack-reserve nelisp-standalone--windows-stack-reserve
                                 :stack-commit nelisp-standalone--windows-stack-commit))))

(defun nelisp-project-build-runtime ()
  "Provision the reusable application runtime at NELISP_PROJECT_OUTPUT."
  (let ((nelisp-standalone--recompiled nil)
        (file (expand-file-name "nelisp-project-payload-start.el"
                                (file-name-directory
                                 (locate-library "nelisp-project-build")))))
    (if (eq (nelisp-standalone-arena-rewrite-target) 'windows-x86_64)
        (nelisp-project-build-windows-runtime file (getenv "NELISP_PROJECT_OUTPUT"))
      (nelisp-standalone-build-application
       file "nelisp-project-payload-start" (getenv "NELISP_PROJECT_OUTPUT")))))

(provide 'nelisp-project-build)
;;; nelisp-project-build.el ends here

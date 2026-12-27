;;; nelisp-darwin-process-syscall-test.el --- Darwin process ABI tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(setq load-prefer-newer t)

(let* ((this (or load-file-name buffer-file-name))
       (root (file-name-directory
              (directory-file-name
               (file-name-directory this)))))
  (dolist (dir '("lisp" "src" "scripts"))
    (add-to-list 'load-path (expand-file-name dir root))))

(require 'nelisp-standalone-build)
(require 'nelisp-aot-compiler)

(defun nelisp-darwin-process-syscall-test--defun (name forms)
  (cl-find-if (lambda (form)
                (and (consp form) (eq (car form) 'defun)
                     (eq (cadr form) name)))
              forms))

(defun nelisp-darwin-process-syscall-test--contains (needle tree)
  (cond
   ((equal needle tree) t)
   ((consp tree)
    (or (nelisp-darwin-process-syscall-test--contains needle (car tree))
        (nelisp-darwin-process-syscall-test--contains needle (cdr tree))))))

(ert-deftest nelisp-darwin-process-syscalls-go-through-libsystem ()
  "Fork and pipe are calls of libSystem on macOS, with no register fixture.
`nl_sys_fork' and `nl_sys_pipe' answer as the Linux calls do; their
behaviour is compared in nelisp-darwin-libsystem-test.el."
  (require 'nelisp-darwin-libsystem)
  (let* ((nelisp-standalone--target 'macos-aarch64)
         (forms (nelisp-standalone--reader-os-source-forms)))
    (dolist (row '((nl_os_process_fork nl_sys_fork)
                   (nl_os_process_pipe nl_sys_pipe)))
      (let* ((form (nelisp-darwin-process-syscall-test--defun (car row) forms))
             (flat (flatten-tree (nelisp-standalone--target-syscalls form))))
        (should form)
        (should (memq (cadr row) flat))
        (should-not (memq 'syscall-direct flat))
        (should-not (memq 'syscall-direct-store-x1 flat))))))

(ert-deftest nelisp-darwin-process-syscalls-aot-compile ()
  "The rewritten fork and pipe helpers reach the arm64 emitter."
  (let* ((nelisp-standalone--target 'macos-aarch64)
         (forms (nelisp-standalone--reader-os-source-forms))
         (path (make-temp-file "nelisp-darwin-process-syscall-" nil ".o")))
    (unwind-protect
        (progn
          (nelisp-aot-compile-to-object
           (nelisp-standalone--target-syscalls
            `(seq ,(nelisp-darwin-process-syscall-test--defun
                    'nl_os_process_fork forms)
                  ,(nelisp-darwin-process-syscall-test--defun
                    'nl_os_process_pipe forms)))
           path :arch 'aarch64 :format 'mach-o)
          (should (> (file-attribute-size (file-attributes path)) 0)))
      (ignore-errors (delete-file path)))))

(provide 'nelisp-darwin-process-syscall-test)

;;; nelisp-darwin-process-syscall-test.el ends here

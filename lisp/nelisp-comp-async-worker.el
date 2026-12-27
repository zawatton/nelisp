;;; nelisp-comp-async-worker.el --- Child process for an async ELN job -*- lexical-binding: t; -*-

(declare-function syscall-direct "ext:nelisp-runtime" (nr a0 a1 a2 a3 a4 a5))

(declare-function comp-el-to-eln-filename "comp.c" (filename &optional base-dir))
(defvar native-comp-always-compile)
(defvar native-comp-eln-load-path)
(defvar comp-running-batch-compilation)

(defun nelisp-comp-async-worker (source load directory cache always-compile)
  "Compile SOURCE in a child and write its result to the parent's DIRECTORY."
  ;; A compiler must yield CPU to the frontend under load.
  (when (or (eq system-type 'darwin)
            (and (eq system-type 'gnu/linux)
                 (string-prefix-p "x86_64" system-configuration)))
    (syscall-direct 141 0 0 10 0 0 0))
  (let ((temporary-file-directory (file-name-as-directory directory))
        (native-comp-eln-load-path cache)
        (native-comp-always-compile always-compile)
        (comp-running-batch-compilation t)
        (process-environment (copy-sequence process-environment))
        result)
    ;; The parent owns this directory and cleans it even if we are killed.
    (setenv "XDG_CACHE_HOME" directory)
    (setq result
          (condition-case err
              (if (not (native-comp-available-p))
                  '(fallback "native compilation unavailable")
                (require 'nelisp-comp)
                (let ((output (comp-el-to-eln-filename source)))
                  (unless (file-writable-p output)
                    (signal 'file-error (list "Cannot write output" output)))
                  (if (or always-compile load (file-newer-than-file-p source output))
                      (progn
                        (native-compile source (expand-file-name "unit.eln" directory))
                        (list 'compiled output))
                    (list 'cached output))))
            (error
             (list (if (memq (car err) '(file-error file-missing permission-denied
                                         invalid-read-syntax end-of-file))
                       'failed
                     'fallback)
                   (if (and (eq (car err) 'native-ice)
                            (equal (cadr err) "Unsupported LIMPLE for the ELN leaf emitter"))
                       "This form is not supported by the NeLisp native compiler yet"
                     (error-message-string err))))))
    (with-temp-file (expand-file-name "result" directory)
      (prin1 result (current-buffer)))
    (kill-emacs 0)))

(provide 'nelisp-comp-async-worker)

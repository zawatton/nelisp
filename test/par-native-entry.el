;;; par-native-entry.el --- Public native compiler entry points -*- lexical-binding: t; -*-

(defvar native-comp-eln-load-path)
(defvar comp-native-version-dir)
(defvar command-line-args-left)
(defvar par-native-entry-special 'outside)
(defvar par-native-entry-cleanups nil)

(defun par-native-entry-row (name value)
  (prin1 (list name value))
  (terpri))

(defun par-native-entry-write (file text)
  (write-region (concat ";;; -*- lexical-binding: t; -*-\n" text)
                nil file nil 'silent))

(let* ((directory (make-temp-file "par-native-entry-" t))
       (native-comp-eln-load-path (list (expand-file-name "cache" directory)))
       (source (expand-file-name "entry.el" directory))
       (batch (expand-file-name "entry-batch.el" directory))
       (bad (expand-file-name "entry-bad.el" directory)))
  (unwind-protect
      (progn
        (par-native-entry-write source
         "(defvar par-native-entry-special)
(defvar par-native-entry-cleanups)
(defun par-native-entry-args (first &optional second &rest more)
  \"Return the arguments as received.\"
  (interactive \"p\")
  (list first second more))
(defun par-native-entry-closure (value)
  (lambda (other) (list value other)))
(defun par-native-entry-special-value () par-native-entry-special)
(defun par-native-entry-exit (call)
  (let ((par-native-entry-special 'inside))
    (unwind-protect (funcall call)
      (push (par-native-entry-special-value) par-native-entry-cleanups))))
(defun par-native-entry-handle (call)
  (condition-case err (catch 'entry (par-native-entry-exit call))
    (arith-error (car err))))
(defun par-native-entry-gc (value)
  (let ((kept (list value)))
    (garbage-collect)
    (garbage-collect)
    kept))
(garbage-collect)
(provide 'par-native-entry-fixture)
")
        ;; Compile before any explicit availability question or private setup.
        (let ((eln (native-compile source)))
          (par-native-entry-row 'compile
                                (and (string-suffix-p ".eln" eln)
                                     (file-regular-p eln)))
          (par-native-entry-row 'available (native-comp-available-p))
          (require 'comp-common)
          (require 'comp-run)
          (par-native-entry-row
           'compiler-advice
           (let (advised)
             (mapatoms (lambda (name)
                         (when (and (string-prefix-p "comp-" (symbol-name name))
                                    (fboundp name)
                                    (advice--p (symbol-function name)))
                           (push name advised))))
             (sort advised #'string<)))
          (par-native-entry-row 'load (load eln nil t t))
          (fmakunbound 'par-native-entry-args)
          (par-native-entry-row
           'load-by-name
           (if (fboundp 'nelisp--native-subr-create)
               (load (file-name-nondirectory eln) nil t)
             (load (locate-eln-file (file-name-nondirectory eln)) nil t))))
        (par-native-entry-row 'loaded
                              (and (featurep 'par-native-entry-fixture)
                                   (native-comp-function-p
                                    (symbol-function 'par-native-entry-args))))
        (par-native-entry-row 'arguments
                              (list (par-native-entry-args 1)
                                    (par-native-entry-args 1 2 3 4)))
        (par-native-entry-row 'metadata
                              (list (interactive-form 'par-native-entry-args)
                                    (documentation 'par-native-entry-args)))
        (par-native-entry-row 'closure
                              (funcall (par-native-entry-closure 'held) 'added))
        (par-native-entry-row 'dynamic
                              (par-native-entry-handle #'par-native-entry-special-value))
        (par-native-entry-row 'throw
                              (par-native-entry-handle (lambda () (throw 'entry 7))))
        (par-native-entry-row 'signal
                              (par-native-entry-handle (lambda () (signal 'arith-error nil))))
        (par-native-entry-row 'cleanup
                              (list par-native-entry-cleanups par-native-entry-special))
        (let ((wrapper (lambda (function &rest args)
                         (cons 'advised (apply function args)))))
          (advice-add 'par-native-entry-args :around wrapper)
          (unwind-protect
              (par-native-entry-row 'advice (par-native-entry-args 8 9))
            (advice-remove 'par-native-entry-args wrapper)))
        (let ((gc-cons-threshold 4096))
          (par-native-entry-row 'gc (par-native-entry-gc (list 'rooted 23))))
        (require 'bytecomp)
        (fset 'par-native-entry-bytecode (byte-compile (lambda (x) (+ x 1))))
        (par-native-entry-row 'bytecode-recompile
                              (condition-case err
                                  (native-compile 'par-native-entry-bytecode)
                                (native-compiler-error (list (car err) (cadr err)))))
        (par-native-entry-write bad "(defun par-native-entry-bad () ) ]\n")
        (par-native-entry-row 'source-error
                              (condition-case err (native-compile bad)
                                (error (car err))))
        (par-native-entry-write batch "(defun par-native-entry-batch () 29)\n")
        (let* ((command-line-args-left (list batch))
               (eln (car (batch-native-compile))))
          (load eln nil t t)
          (par-native-entry-row 'batch
                                (list (native-comp-function-p
                                       (symbol-function 'par-native-entry-batch))
                                      (par-native-entry-batch)))))
    (delete-directory directory t)))

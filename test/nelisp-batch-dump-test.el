;;; nelisp-batch-dump-test.el --- Batch subprocess startup parity -*- lexical-binding: t; -*-

(require 'ert)
(require 'subr-x)

(defconst nelisp-batch-dump-test--root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name)))))

(defun nelisp-batch-dump-test--run (binary form &optional options)
  "Run the exact Emacs batch child interface, retaining both output streams."
  (let ((err (make-temp-file "batchdump-stderr-")))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process binary nil (list t err) nil
                               (append options (list "-Q" "--batch")
                                       (when form (list "--eval" form))))))
            (list status (buffer-string)
                  (with-temp-buffer (insert-file-contents err) (buffer-string)))))
      (delete-file err))))

(defmacro nelisp-batch-dump-test--environment (&rest body)
  (declare (indent 0))
  `(let* ((binary (expand-file-name
                   (or (getenv "NELISP_BATCHDUMP_BINARY") "target/nelisp")
                   nelisp-batch-dump-test--root))
          (gnu (or (executable-find "emacs-31.1")
                   (and (= emacs-major-version 31) (= emacs-minor-version 1)
                        (expand-file-name invocation-name invocation-directory))))
          ;; Host-only ERT jobs need not have the optional native editor dump.
          (work (when (and (eq system-type 'gnu/linux) gnu
                           (file-executable-p binary)
                           (file-readable-p
                            (expand-file-name "../build/nemacs-runtime.dump"
                                              (file-name-directory binary))))
                  (make-temp-file "batchdump-" t)))
          (default-directory (if work (file-name-as-directory work) default-directory))
          (process-environment (copy-sequence process-environment)))
     (skip-unless work)
     (setenv "HOME" work)
     (setenv "NELISP_HOME" nil)
     (setenv "NELISP_NO_RUNTIME_DUMP" nil)
     (unwind-protect (progn ,@body) (delete-directory work t))))

(ert-deftest nelisp-batch-dump-version-and-child ()
  (nelisp-batch-dump-test--environment
    (should (equal (nelisp-batch-dump-test--run binary nil) '(0 "" "")))
    (let* ((started (float-time))
           (result (nelisp-batch-dump-test--run binary "(princ (emacs-version))")))
      (should (= (car result) 0))
      (should (string-match-p "\\`GNU Emacs 31\\.1" (cadr result)))
      (should-not (string-match-p "\"" (cadr result)))
      (should (equal (nth 2 result) ""))
      ;; Timing is reported by the focused benchmark; avoid a load-sensitive
      ;; wall-clock assertion in ERT.
      (message "bare batch version: %.6fs" (- (float-time) started)))
    (should
     (equal (nelisp-batch-dump-test--run
             binary
             "(with-temp-buffer (let ((rc (call-process (expand-file-name invocation-name invocation-directory) nil t nil \"-Q\" \"--batch\" \"--eval\" \"(princ \\\"child-ok\\\")\"))) (princ (format \"%s:%s\" rc (buffer-string)))))")
            '(0 "0:child-ok" "")))))

(ert-deftest nelisp-batch-dump-diagnostics-match-gnu ()
  (nelisp-batch-dump-test--environment
    (with-temp-file "x.el"
      (insert ";;; x.el --- Fixture\n(defun batchdump-fixture ()\n  \"bad doc\"\n  (batchdump-undefined batchdump-free))\n"))
    (dolist (form '("(progn (setq byte-compile-warnings t) (byte-compile-file \"x.el\"))"
                    "(progn (require 'checkdoc) (checkdoc-file \"x.el\"))"))
      (let ((expected (nelisp-batch-dump-test--run gnu form))
            (actual (nelisp-batch-dump-test--run binary form)))
        (should (= (car expected) 0))
        (should (= (car actual) 0))
        (should (equal (cadr actual) (cadr expected)))
        (should-not (string-empty-p (string-trim (nth 2 expected))))
        ;; Stream separation, wording, file, line and column all matter.
        (should (equal (string-trim (nth 2 actual))
                       (string-trim (nth 2 expected))))))))

(ert-deftest nelisp-batch-dump-executable-relative-layouts ()
  (nelisp-batch-dump-test--environment
    (dolist (layout '("build" "lib/nelisp"))
      (let* ((root (expand-file-name (concat "moved " layout)))
             (exe (expand-file-name "bin/nelisp" root))
             (dump (expand-file-name (concat layout "/nemacs-runtime.dump") root)))
        (make-directory (file-name-directory exe) t)
        (make-directory (file-name-directory dump) t)
        (copy-file binary exe)
        (copy-file (expand-file-name "../build/nemacs-runtime.dump"
                                    (file-name-directory binary)) dump)
        (should (= 0 (car (nelisp-batch-dump-test--run exe "(princ (emacs-version))"))))
        (let ((result (nelisp-batch-dump-test--run
                       exe "(princ (fboundp 'nemacs-runtime-dump-reinit))")))
          ;; The moved layout has no lisp/ and packages/: that one warning
          ;; is expected (nemacs-dump-tree-smoke.py), and nothing else.
          (should (equal (list (car result) (cadr result)) '(0 "t")))
          (should (string-match-p
                   "\\`Warning: NeLisp Lisp tree .*: missing lisp, packages; [^\n]*\n\\'"
                   (nth 2 result))))))))

(ert-deftest nelisp-batch-dump-bootstrap-opt-out ()
  (nelisp-batch-dump-test--environment
    (let ((form "(princ (fboundp 'nemacs-runtime-dump-reinit))"))
      (should (equal (nelisp-batch-dump-test--run
                      binary form '("--no-runtime-dump")) '(0 "nil" "")))
      (setenv "NELISP_NO_RUNTIME_DUMP" "1")
      (should (equal (nelisp-batch-dump-test--run binary form) '(0 "nil" "")))
      (should (equal (nelisp-batch-dump-test--run
                      binary form
                      (list "--cold-load-from"
                            (expand-file-name "../build/nemacs-runtime.dump"
                                              (file-name-directory binary))))
                     '(0 "t" ""))))))

(ert-deftest nelisp-batch-dump-path-invocation ()
  (nelisp-batch-dump-test--environment
    (let ((exec-path (cons (file-name-directory binary) exec-path)))
      (should
       (equal (nelisp-batch-dump-test--run
               (file-name-nondirectory binary)
               "(princ (file-equal-p (expand-file-name invocation-name invocation-directory) \"/proc/self/exe\"))")
              '(0 "t" ""))))))

(ert-deftest nelisp-batch-dump-variable-watchers ()
  (nelisp-batch-dump-test--environment
    (let ((form "(let* ((events nil) (watcher (lambda (sym val op where) (push val events)))) (defvar batchdump-watched 0) (add-variable-watcher 'batchdump-watched watcher) (setq batchdump-watched 1) (remove-variable-watcher 'batchdump-watched watcher) (setq batchdump-watched 2) (princ (equal events '(1))))"))
      (should (equal (nelisp-batch-dump-test--run gnu form) '(0 "t" "")))
      (should (equal (nelisp-batch-dump-test--run binary form) '(0 "t" ""))))))

(provide 'nelisp-batch-dump-test)
;;; nelisp-batch-dump-test.el ends here

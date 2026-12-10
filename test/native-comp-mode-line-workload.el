;;; native-comp-mode-line-workload.el --- Run the synthetic mode-line workload -*- lexical-binding: t; -*-

(defvar native-comp-jit-compilation)
(defvar native-comp-eln-load-path)
(defvar native-comp-async-jobs-number)
(defvar native-comp-async-cu-done-functions)
(defvar comp-files-queue)
(defvar comp-async-compilations)
(defvar nc-mode-line-load-count)
(defvar nc-mode-line-label)
(defvar nc-mode-line-index)
(defvar nc-mode-line-dirty)
(defvar nc-mode-line-epochs)

(require 'cl-lib)
(require 'cl-extra)

(defconst nc-mode-line-source
  (expand-file-name "native-comp-mode-line-lib.el" (file-name-directory load-file-name)))

(defun nc-mode-line-symbols (source)
  (with-temp-buffer
    (insert-file-contents source)
    (let (names)
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (eq (car-safe form) 'defun) (push (cadr form) names))))
        (end-of-file (nreverse names))))))

(defun nc-mode-line-driver (segments)
  (mapconcat #'funcall segments ""))

(defun nc-mode-line-run (count tier &optional replace-one)
  "Run COUNT driver calls at TIER, either bytecode or jit.
REPLACE-ONE changes one segment while the job is queued for parity tests.
The test binds noninteractive and after-init-time for the fixture's load
only, so batch runners can exercise the real async JIT path."
  (let* ((directory (make-temp-file "nc-mode-line-" t))
         (default-directory (file-name-as-directory directory))
         (user-emacs-directory (expand-file-name "user/" directory))
         (native-comp-eln-load-path (list (expand-file-name "eln/" directory)))
         (native-comp-jit-compilation nil)
         (native-comp-async-jobs-number 1)
         (local (fboundp 'nelisp--native-subr-create))
         (file (expand-file-name "workload.el" directory))
         (segments (nc-mode-line-symbols nc-mode-line-source))
         (runner (if local 'nelisp-comp-async--step 'comp--run-async-workers))
         (paused t)
         (pause (lambda (fn &rest args) (unless paused (apply fn args))))
         complete
         (native-comp-async-cu-done-functions
          (list (lambda (source) (when (equal source file) (setq complete t)))))
         (nc-mode-line-load-count 0)
         (redefined (and replace-one (car segments)))
         (replacement (and redefined (lambda () "replacement")))
         before expected compiled elapsed)
    (unwind-protect
        (progn
          (unless (= (length segments) 50) (error "Expected 50 segments"))
          (make-directory user-emacs-directory t)
          (make-directory (car native-comp-eln-load-path) t)
          (copy-file nc-mode-line-source file)
          (require 'bytecomp)
          (require 'comp-run)
          (unless (byte-compile-file file) (error "Fixture byte compilation failed"))
          (with-temp-buffer
            (rename-buffer " *nc-mode-line-workload*" t)
            (setq-local nc-mode-line-label "project")
            (setq-local nc-mode-line-index 3)
            (setq-local nc-mode-line-dirty t)
            (setq-local nc-mode-line-epochs '(1 2 3))
            (let ((previous (frame-parameter nil 'nc-mode-line-project)))
              (unwind-protect
                  (progn
                    (set-frame-parameter nil 'nc-mode-line-project "workspace")
                    (insert "line")
                    (unwind-protect
                        (progn
                          (when (eq tier 'jit) (advice-add runner :around pause))
                          (let ((noninteractive nil) (after-init-time (current-time))
                                (native-comp-jit-compilation (eq tier 'jit)))
                            (load (file-name-sans-extension file) nil t))
                          (setq before (mapcar #'symbol-function segments))
                          (unless (cl-every #'byte-code-function-p before)
                            (error "Fixture did not load as bytecode"))
                          (when redefined (defalias redefined replacement))
                          (setq expected (nc-mode-line-driver segments))
                          (unless (and (string-search "workspace" expected)
                                       (string-search " E1" expected))
                            (error "Unexpected driver result"))
                          (when (eq tier 'jit)
                            ;; GNU schedules pending C calls through the event loop.
                            (sleep-for 0.1)
                            (unless (eq (cdr (assoc file comp-files-queue)) 'late)
                              (error "Fixture did not enter the deferred queue"))
                            (setq paused nil)
                            (funcall runner)
                            (let ((deadline (+ (float-time) 240)))
                              (while (and (not complete) (< (float-time) deadline))
                                (sleep-for 0.015)))
                            (unless (and complete (not (gethash file comp-async-compilations))
                                         (not (assoc file comp-files-queue)))
                              (error "Deferred mode-line compilation did not complete"))))
                      (when (eq tier 'jit) (advice-remove runner pause)))
                    (setq compiled
                          (cl-count-if #'native-comp-function-p
                                       (mapcar #'symbol-function segments)))
                    (unless (= compiled (if (eq tier 'jit) (- 50 (if redefined 1 0)) 0))
                      (error "Unexpected native segment count %d at %S" compiled tier))
                    (when (and redefined (not (eq (symbol-function redefined) replacement)))
                      (error "Deferred load replaced a redefined segment"))
                    (unless (= nc-mode-line-load-count 1)
                      (error "Late load replayed top-level effects"))
                    (unless (equal-including-properties expected (nc-mode-line-driver segments))
                      (error "Mode-line output differs from the bytecode definitions"))
                    (let ((start (float-time)))
                      (dotimes (_ count) (nc-mode-line-driver segments))
                      (setq elapsed (- (float-time) start))))
                (set-frame-parameter nil 'nc-mode-line-project previous))))
          (list compiled elapsed))
      (delete-directory directory t))))

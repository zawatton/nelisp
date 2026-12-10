;;; native-comp-stage5.el --- JIT and trampoline process assertions -*- lexical-binding: t; -*-

(defvar comp-files-queue)
(defvar comp-async-buffer-name)
(defvar comp-async-compilations)
(defvar comp-installed-trampolines-h)
(defvar native-comp-async-jobs-number)
(defvar native-comp-async-report-warnings-errors)
(defvar native-comp-async-all-done-hook)
(defvar native-comp-async-cu-done-functions)
(defvar native-comp-async-env-modifier-form)
(defvar native-comp-eln-load-path)
(defvar native-comp-enable-subr-trampolines)
(defvar native-comp-jit-compilation)
(defvar native-comp-jit-compilation-deny-list)

(defun nc-stage5-check (value message)
  (unless value (error "%s" message)))

(defun nc-stage5-wait (predicate message &optional seconds)
  (let ((deadline (+ (float-time) (or seconds 90))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (sleep-for 0.02))
    (nc-stage5-check (funcall predicate) message)))

(defun nc-stage5-advice (local root)
  (let* ((original (symbol-function 'car))
         (example (list 'original))
         (calls 0)
         (wrapper (lambda (fn arg)
                    (setq calls (1+ calls))
                    (if (eq arg example) 'advised (funcall fn arg))))
         (native-comp-enable-subr-trampolines nil))
    (unwind-protect
        (progn
          (advice-add 'car :around wrapper)
          (nc-stage5-check (eq (funcall 'car example) 'advised)
                           "Symbol call missed advice with trampolines disabled")
          (advice-remove 'car wrapper)
          (nc-stage5-check (not (and (boundp 'comp-installed-trampolines-h)
                                     (gethash 'car comp-installed-trampolines-h)))
                           "Disabled trampoline was installed")
          (setq native-comp-enable-subr-trampolines (expand-file-name "trampolines" root))
          (advice-add 'car :around wrapper)
          (nc-stage5-check (eq (funcall 'car example) 'advised) "Symbol call missed advice")
          (nc-stage5-check (eq (funcall original example) 'original)
                           "Captured primitive followed symbol advice")
          (setq calls 0)
          (let ((output (format "%05d: %.2s" 17 "abc"))
                (observed calls))
            (nc-stage5-check (and (equal output "00017: ab") (zerop observed))
                             "Internal formatter called advised car"))
          (if local
              (let ((trampoline (comp-trampoline-search 'car)))
                (nc-stage5-check (and trampoline (eq (funcall trampoline example) 'advised))
                                 "Installed trampoline missed advice"))
            (nc-stage5-check
             (file-regular-p (expand-file-name (comp-trampoline-filename 'car)
                                              native-comp-enable-subr-trampolines))
             "GNU did not write the trampoline to the configured directory")))
      (advice-remove 'car wrapper))))

(defun nc-stage5-inject-fallback (command)
  ;; r101 workers receive a job file as their last argument.
  (let ((program (car (last command))))
    (with-temp-buffer
      (insert-file-contents program)
      (goto-char (point-min))
      (forward-line 1)
      (insert "(with-eval-after-load 'nelisp-comp\n"
              "  (advice-add 'comp--native-compile :before\n"
              "    (lambda (input &rest _)\n"
              ;; The availability probe compiles a symbol, not a file.
              "      (when (stringp input) (signal 'native-ice '(\"stage5 fallback\"))))))\n")
      (write-region nil nil program nil 'silent)))
  command)

(defun nc-stage5-jit (case local source)
  (let* ((elc (concat source "c"))
         (base (file-name-sans-extension source))
         (done 0)
         (late-loads 0)
         (native-comp-jit-compilation t)
         (native-comp-jit-compilation-deny-list (and (eq case 'deny) '("/leaf\\.el\\'")))
         (native-comp-async-jobs-number 1)
         (native-comp-async-report-warnings-errors 'silent)
         (native-comp-async-all-done-hook nil)
         (native-comp-async-cu-done-functions
          (list (lambda (file) (when (equal file source) (setq done (1+ done))))))
         (pause t)
         (runner (if local 'nelisp-comp-async--step 'comp--run-async-workers))
         (pause-runner (lambda (fn &rest args) (unless pause (apply fn args))))
         (record-late-load (lambda (fn file &optional late)
                             (prog1 (funcall fn file late)
                               (when late (setq late-loads (1+ late-loads))))))
         (native-comp-async-env-modifier-form
          (when (and (not local) (eq case 'fallback))
            '(signal 'native-ice '("stage5 fallback")))))
    (nc-stage5-check (eq (not noninteractive) (not (eq case 'batch)))
                     "Unexpected startup mode")
    (when (and (eq case 'fallback) local)
      (advice-add 'nelisp-comp-async--command :filter-return #'nc-stage5-inject-fallback))
    (advice-add runner :around pause-runner)
    (when local
      (let ((native-comp-enable-subr-trampolines nil))
        (advice-add 'native-elisp-load :around record-late-load)))
    (unwind-protect
        (progn
          (when (eq case 'interactive)
            (load elc nil t t)
            (sleep-for 0.1)
            (nc-stage5-check (not (assoc source comp-files-queue))
                             "An explicit .elc request queued native compilation"))
          (load base nil t)
          (let ((bytecode (symbol-function 'nc-stage5-leaf)))
            (nc-stage5-check (byte-code-function-p bytecode) "Fixture did not load as bytecode")
            (sleep-for 0.1)
            (when (memq case '(batch deny))
              (nc-stage5-check (not (assoc source comp-files-queue)) "Ineligible source was queued")
              (nc-stage5-check (not (gethash source comp-async-compilations))
                               "Ineligible source started a worker")
              (nc-stage5-check (= done 0) "Ineligible worker finished"))
            (when (eq case 'deny)
              (setq native-comp-jit-compilation-deny-list nil)
              (load base nil t)
              (setq bytecode (symbol-function 'nc-stage5-leaf)))
            (unless (eq case 'batch)
              (nc-stage5-wait (lambda () (eq (cdr (assoc source comp-files-queue)) 'late))
                              "No deferred queue entry" 5)
              (when (eq case 'redefined) (defalias 'nc-stage5-leaf (lambda () 29)))
              (setq pause nil)
              (if local
                  (progn (setq nelisp-comp-async--timer nil) (nelisp-comp-async--step))
                (comp--run-async-workers))
              (nc-stage5-wait
               (lambda () (and (= done 1)
                               (not (gethash source comp-async-compilations))
                               (not (assoc source comp-files-queue))))
               "Worker did not finish the deferred source")
              (when local
                (nc-stage5-check (= late-loads (if (eq case 'fallback) 0 1))
                                 "Unexpected number of successful late loads"))
              (pcase case
                ('redefined
                 (nc-stage5-check (file-regular-p (comp-el-to-eln-filename source))
                                  "Redefinition case did not produce a native artifact")
                 (nc-stage5-check (= (nc-stage5-leaf) 29)
                                  "Late load overwrote a redefinition"))
                ('fallback
                 (nc-stage5-check (eq bytecode (symbol-function 'nc-stage5-leaf))
                                  "Fallback changed the bytecode definition")
                 (with-current-buffer comp-async-buffer-name
                   (goto-char (point-min))
                   (nc-stage5-check (search-forward "stage5 fallback" nil t)
                                    "Fallback diagnostic missing")
                   (when local
                     (nc-stage5-check (not (search-forward "stage5 fallback" nil t))
                                      "Repeated fallback diagnostic")))
                 (when local
                   (load base nil t)
                   (sleep-for 0.2)
                   (nc-stage5-check (and (= done 1) (not (assoc source comp-files-queue))
                                         (not (gethash source comp-async-compilations)))
                                    "Fallback was retried")))
                (_
                 (nc-stage5-check (and (native-comp-function-p (symbol-function 'nc-stage5-leaf))
                                       (= (nc-stage5-leaf) 17))
                                  "Late load did not replace bytecode with native code"))))))
      (advice-remove runner pause-runner)
      (when local
        (advice-remove 'native-elisp-load record-late-load)))))

(let* ((root (getenv "NC_STAGE5_ROOT"))
       (case (intern (getenv "NC_STAGE5_CASE")))
       (source (expand-file-name "leaf.el" root))
       (local (fboundp 'nelisp--native-subr-create))
       (user-emacs-directory (file-name-as-directory (expand-file-name "user" root)))
       (native-comp-eln-load-path (list (expand-file-name "eln" root)))
       (native-comp-jit-compilation nil))
  (condition-case err
      (progn
        (require 'comp-run)
        (when (and (not local) (eq case 'fallback))
          (require 'cl-extra))
        (if (eq case 'advice)
            (nc-stage5-advice local root)
          (nc-stage5-jit case local source))
        (with-temp-file (expand-file-name "result" root) (insert "PASS\n"))
        (kill-emacs 0))
    (error
     (with-temp-file (expand-file-name "result" root)
       (prin1 err (current-buffer))
       (terpri (current-buffer))
       (when-let ((log (and (bound-and-true-p comp-async-buffer-name)
                            (get-buffer comp-async-buffer-name))))
         (insert (with-current-buffer log
                   (buffer-substring-no-properties
                    (max (point-min) (- (point-max) 1600)) (point-max))))))
     (kill-emacs 1))))

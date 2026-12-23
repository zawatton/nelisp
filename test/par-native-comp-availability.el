;;; par-native-comp-availability.el --- First native compiler use -*- lexical-binding: t; -*-

(let* ((directory (make-temp-file "par-native-availability-" t))
       (source (expand-file-name "leaf.el" directory))
       (artifact (expand-file-name "disass.eln" directory))
       (local (fboundp 'nelisp--native-subr-create))
       (program (if local (nelisp--syscall-readlink "/proc/self/exe")
                  (expand-file-name invocation-name invocation-directory)))
       (argv (when local
               (split-string (nelisp--syscall-read-file "/proc/self/cmdline" t) "\0" t)))
       (dump (cadr (member "--cold-load-from" argv))))
  (unwind-protect
      (progn
        (write-region ";;; -*- lexical-binding: t; -*-\n(defun par-native-availability-leaf () 37)\n"
                      nil source nil 'silent)
        (let* ((cache (list (expand-file-name "cache/" directory)))
               (run
                (lambda (row form &optional path)
                  (let* ((launcher (if path (executable-find "env") program))
                         (stderr (expand-file-name "child.stderr" directory))
                         (setup
                          `(progn
                             ,@(when dump '((nemacs-runtime-dump-reinit)))
                             (setq native-comp-eln-load-path ',cache)
                             ,@(when local
                                 '((when (featurep 'nelisp-comp)
                                     (error "Compiler already loaded at startup"))))
                             (prin1 (list ',row ,form))
                             (terpri)
                             (kill-emacs 0))))
                    (with-temp-buffer
                      (unless
                          (eq 0 (apply #'call-process launcher nil (list t stderr) nil
                                       (append (when path (list (concat "PATH=" path) program))
                                               (cond (dump (list "--cold-load-from" dump))
                                                     ((not local) '("-Q" "--batch")))
                                               (list "--eval" (prin1-to-string setup)))))
                        (insert-file-contents stderr)
                        (error "%S failed: %s" row (buffer-string)))
                      (princ (buffer-string)))))))
          (funcall run 'query-then-compile
                   `(let ((query
                           (with-temp-buffer
                             (insert "one two")
                             (goto-char (point-min))
                             (re-search-forward "one")
                             (let* ((features-before (copy-sequence features))
                                    (history-before (copy-sequence load-history))
                                    (matches (match-data t))
                                    (position (point))
                                    (available (native-comp-available-p)))
                               (and available
                                    (let ((exec-path nil) (load-path nil))
                                      (native-comp-available-p))
                                    (equal features features-before)
                                    (equal load-history history-before)
                                    (equal (match-data t) matches)
                                    (= (point) position)
                                    (or (not ,local) (not (featurep 'nelisp-comp))))))))
                      (unless query (error "Availability query changed state"))
                      (funcall (native-compile '(lambda () 37)))))
          (funcall run 'compile-first
                   `(progn
                      (native-compile ,source ,artifact)
                      (load ,artifact nil t t)
                      (par-native-availability-leaf)))
          (funcall run 'disassemble-first
                   `(progn
                      (load ,artifact nil t t)
                      (with-temp-buffer
                        (disassemble 'par-native-availability-leaf (current-buffer))
                        (and (or (not ,local) (featurep 'nelisp-comp))
                             (progn (goto-char (point-min))
                                    (not (null (search-forward "par_native_availability_leaf"
                                                               nil t))))))))
          (funcall run 'batch-first
                   `(let ((command-line-args-left (list ,source)))
                      (load (car (batch-native-compile)) nil t t)
                      (par-native-availability-leaf)))
          (funcall run 'buffer-compile-first
                   `(with-current-buffer (find-file-noselect ,source)
                      (file-regular-p (emacs-lisp-native-compile))))
          (funcall run 'buffer-compile-and-load-first
                   `(with-current-buffer (find-file-noselect ,source)
                      (emacs-lisp-native-compile-and-load)
                      (par-native-availability-leaf)))
          (funcall run 'async-skip-first
                   `(progn
                      ,@(unless local '((require 'comp-run)))
                      (and (native--compile-async-skip-p ,source nil "does-not-match")
                           (or (not ,local) (featurep 'nelisp-comp)))))
          (funcall run 'async-first
                   `(let ((deadline (+ (float-time) 90)))
                      (setq native-comp-async-jobs-number 1
                            native-comp-async-report-warnings-errors nil)
                      (native-compile-async ,source nil t)
                      (while (and (not (fboundp 'par-native-availability-leaf))
                                  (< (float-time) deadline))
                        (accept-process-output nil 0.02))
                      (and (native-comp-function-p (symbol-function 'par-native-availability-leaf))
                           (par-native-availability-leaf))))
          ;; GNU checks for libgccjit, so these external-linker cases apply
          ;; only to NeLisp. The common output includes their assertion status.
          (funcall run 'empty-path
                   `(or (not ,local)
                        (let ((before (copy-sequence features)))
                          (and (equal (getenv "PATH") "")
                               (not (native-comp-available-p))
                               (equal features before)
                               (condition-case err
                                   (progn (native-compile '(lambda () 37)) nil)
                                 (native-compiler-error
                                  (not (null (string-match-p
                                              "ld" (error-message-string err)))))))))
                   "")
          (let ((linker (expand-file-name "ld" directory)))
            (write-region "#!/bin/sh\nexit 17\n" nil linker nil 'silent)
            (set-file-modes linker #o700)
            (funcall run 'broken-linker
                     `(or (not ,local)
                          (and (native-comp-available-p)
                               (condition-case err
                                   (progn (native-compile '(lambda () 37)) nil)
                                 (native-compiler-error
                                  (not (null (string-match-p
                                              (regexp-quote ,linker)
                                              (error-message-string err))))))))
                     directory))))
    (delete-directory directory t)))

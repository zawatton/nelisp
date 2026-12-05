;;; eat-load.el --- fresh-process Eat dependency benchmark -*- lexical-binding: t; -*-

;; Set EAT_LOAD_DIR to the path printed by bench/eat-fetch.sh.
;; Run from the repository root with emacs-31.1 -Q --batch -l bench/eat-load.el.
;; For NeLisp, use target/nelisp-dynamic --cold-load-from build/nemacs-runtime.dump
;; --eval '(progn (nemacs-runtime-dump-reinit) (load-file "bench/eat-load.el"))'.
;; For form timings use a separate fresh process per target and set
;; EAT_LOAD_FORMS to url, tramp, eat, or eat-load-synthetic. The Eat form
;; mode preloads dependencies already present in the NeLisp image.
;; EAT_LOAD_PROFILE names the report file for a separate NeLisp profiling
;; run. EAT_LOAD_PROFILE_FEATURE selects the require to profile.
;; EAT_LOAD_STATE prints parity data grouped by require. EAT_LOAD_STOP
;; ends after a named require, or just before it with EAT_LOAD_CONTROL=1.
;; EAT_LOAD_NO_GC raises the automatic GC threshold for profiling.
;; EAT_LOAD_COMPILED_LISP points to the GNU 31.1 installed Lisp directory
;; if the image defaults to vendor source. Use the same directory on both
;; engines to measure the same compiled inputs.

(defvar eat-load--features
  '(compat color url tramp term/xterm eat))

(defun eat-load--seconds ()
  (float-time (current-time)))

(defun eat-load--time-require (feature)
  (let* ((loaded (featurep feature))
         (start (eat-load--seconds)))
    (require feature)
    (princ (format "REQUIRE\t%s\t%.6f\t%s\n"
                   feature (- (eat-load--seconds) start)
                   (if loaded "preloaded" "fresh")))))

(defun eat-load--form-name (form)
  (cond
   ((byte-code-function-p form) 'byte-code)
   ((consp form)
    (if (memq (car form) '(defvar defconst defalias defun))
        (list (car form) (cadr form))
      (car form)))
   (t (type-of form))))

(defun eat-load--time-forms (feature)
  (when (featurep feature)
    (error "Form timing requires an unloaded feature: %s" feature))
  (when (eq feature 'eat)
    (dolist (dependency '(subr-x cl-lib ansi-color shell term))
      (require dependency)))
  (let* ((library (locate-library (symbol-name feature)))
         (load-file-name library)
         (load-in-progress t)
         (current-load-list nil)
         (index 0)
         (total 0.0)
         rows)
    (unless (and library (string-match-p "\\.elc\\'" library))
      (error "Expected compiled library for %s, found %S" feature library))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally library)
      (let (form start elapsed)
        (while (condition-case nil
                   (progn (setq form (read (current-buffer))) t)
                 (end-of-file nil))
          (setq index (1+ index)
                start (eat-load--seconds))
          (save-current-buffer (eval form t))
          (setq elapsed (- (eat-load--seconds) start)
                total (+ total elapsed))
          (push (list elapsed index (eat-load--form-name form)) rows))))
    (princ (format "FORMS\t%s\t%.6f\t%d\n" feature total index))
    (let ((sorted (sort rows (lambda (a b) (> (car a) (car b)))))
          (remaining 20))
      (while (and sorted (> remaining 0))
        (let ((row (pop sorted)))
          (princ (format "FORM\t%s\t%d\t%.6f\t%S\n"
                         feature (nth 1 row) (car row) (nth 2 row))))
        (setq remaining (1- remaining))))))

(defun eat-load--state ()
  (let ((state (make-hash-table :test 'eq)))
    (mapatoms
     (lambda (symbol)
       (let ((flags (list (fboundp symbol) (boundp symbol)))
             (custom (let (properties)
                       (dolist (key '(custom-type standard-value custom-version
                                     custom-package-version))
                         (when (plist-member (symbol-plist symbol) key)
                           (push (cons key (get symbol key)) properties)))
                       (nreverse properties)))
             (members (get symbol 'custom-group)))
         ;; Custom mutates the group's list in place when adding members.
         (puthash symbol (list flags custom (copy-sequence members)) state))))
    state))

(defun eat-load--print-state (feature before)
  (let ((after (eat-load--state))
        rows)
    (maphash
     (lambda (symbol entry)
       (let ((old (gethash symbol before)))
         (when (and (caar entry) (not (caar old)))
           (push (list symbol 'fbound) rows))
         (when (and (cadar entry) (not (cadar old)))
           (push (list symbol 'bound) rows))
         (unless (equal (nth 1 entry) (nth 1 old))
           (push (list symbol 'custom (nth 1 entry)) rows))
         (unless (equal (nth 2 entry) (nth 2 old))
           (push (list symbol 'group (nth 2 entry)) rows))
         (when (and (eq feature 'tramp) (cadar entry)
                    (or (eq symbol 'tramp-methods)
                        (and (string-match-p "\\`tramp-.*regexp" (symbol-name symbol))
                             (stringp (symbol-value symbol)))))
           (push (list symbol 'value (symbol-value symbol)) rows))))
     after)
    (let ((print-length nil)
          (print-level nil)
          (print-escape-newlines t))
      (dolist (line (sort (mapcar #'prin1-to-string rows) #'string<))
        (princ (format "STATE\t%s\t%s\n" feature line))))))

(let* ((directory (getenv "EAT_LOAD_DIR"))
       (compiled-lisp (getenv "EAT_LOAD_COMPILED_LISP"))
       (selected (getenv "EAT_LOAD_FORMS"))
       (profile (getenv "EAT_LOAD_PROFILE"))
       (state (getenv "EAT_LOAD_STATE"))
       (stop (getenv "EAT_LOAD_STOP"))
       (control (equal (getenv "EAT_LOAD_CONTROL") "1"))
       (profile-feature (or (getenv "EAT_LOAD_PROFILE_FEATURE") "tramp")))
  (when (getenv "EAT_LOAD_NO_GC")
    (setq gc-cons-threshold most-positive-fixnum))
  (when compiled-lisp
    (let (directories)
      (dolist (entry (directory-files compiled-lisp t "^[^.]"))
        (when (file-directory-p entry)
          (push entry directories)))
      (setq load-path (append (cons (expand-file-name compiled-lisp)
                                   (nreverse directories))
                             load-path))))
  (when directory
    (add-to-list 'load-path (expand-file-name directory)))
  (when (and (not (locate-library "eat"))
             (locate-library "eat-load-synthetic"))
    (setq eat-load--features
          '(compat color url tramp term/xterm eat-load-synthetic)))
  (when profile
    (load (expand-file-name "lisp/nelisp-profiler.el") nil t))
  (when (and selected (not (member selected (mapcar #'symbol-name eat-load--features))))
    (error "Unknown EAT_LOAD_FORMS feature %s" selected))
  (catch 'eat-load--done
    (dolist (feature eat-load--features)
      (cond
       ((and control (equal (symbol-name feature) stop))
        (throw 'eat-load--done t))
       ((equal (symbol-name feature) selected)
        (eat-load--time-forms feature)
        (throw 'eat-load--done t))
       ((and (eq feature 'eat) (not (locate-library "eat")))
        (princ "SKIP\teat\tfixture unavailable\n"))
       ((and profile (equal (symbol-name feature) profile-feature))
        (nelisp-profiler-start)
        (unwind-protect (eat-load--time-require feature)
          (nelisp-profiler-stop))
        (nelisp-profiler-report profile)
        (throw 'eat-load--done t))
       (t
        (let ((before (when state (eat-load--state))))
          (eat-load--time-require feature)
          (when state (eat-load--print-state feature before)))
        (when (equal (symbol-name feature) stop)
          (throw 'eat-load--done t)))))))

;;; eat-load.el ends here

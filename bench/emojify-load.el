;;; emojify-load.el --- benchmark emojify startup and scans -*- lexical-binding: t; -*-
;;
;; Run bench/emojify-fetch.sh, then start a fresh process for each sample:
;;   emacs-31.1 -Q --batch -l bench/emojify-load.el -f emojify-bench-run
;;   target/nelisp-dynamic --cold-load-from build/nemacs-runtime.dump --eval \
;;     '(progn (nemacs-runtime-dump-reinit) (load (expand-file-name "bench/emojify-load.el") nil t t) (emojify-bench-run))'
;; Set EMOJIFY_BENCH_VERIFY=1 for a separate run that prints canonical data
;; and match positions (lines beginning with PAR). Set EMOJIFY_BENCH_NO_GC=1
;; for instruction profiling. Set EMOJIFY_BENCH_STOP_BEFORE or
;; EMOJIFY_BENCH_STOP_AFTER to a TIME row name to bracket a Callgrind run.
;; EMOJIFY_BENCH_SCAN_ONLY selects one scan without running earlier scans.

(defvar emojify-bench-root
  (expand-file-name "../build/emojify-fixture" (file-name-directory load-file-name)))

(defvar emojify-emoji-styles)
(defvar emojify-display-style)
(defvar emojify-emojis)
(defvar emojify--user-emojis)
(defvar emojify-regexps)
(defvar emojify--user-emojis-regexp)
(defvar emojify-bench-matches nil)
(defvar emojify-bench-timed-out nil)
(defvar emojify-bench-stop-before nil)
(defvar emojify-bench-stop-after nil)

(defmacro emojify-bench-time (name &rest forms)
  `(progn
     (when (equal emojify-bench-stop-before ,name)
       (throw 'emojify-bench-stop nil))
     (let ((start (current-time)))
       ,@forms
       (princ (format "TIME %s %.6f\n" ,name
                      (float-time (time-subtract (current-time) start)))))
     (when (equal emojify-bench-stop-after ,name)
       (throw 'emojify-bench-stop nil))))

(defun emojify-bench-canonical (object)
  (cond
   ((hash-table-p object)
    (let (entries)
      (maphash (lambda (key value)
                 (push (cons key (emojify-bench-canonical value)) entries))
               object)
      (list 'hash-table (hash-table-count object)
            (sort entries (lambda (a b) (string< (car a) (car b)))))))
   ((consp object)
    (cons (emojify-bench-canonical (car object))
          (emojify-bench-canonical (cdr object))))
   ((vectorp object)
    (apply #'vector (mapcar #'emojify-bench-canonical object)))
   (t object)))

(defun emojify-bench-par (name result)
  (let ((print-length nil)
        (print-level nil)
        (print-escape-newlines t))
    (princ (format "PAR %s %s\n" name (prin1-to-string result)))))

(defun emojify-bench-record-match (match beg end)
  ;; This hook runs after emojify has validated a candidate, before display.
  (push (list beg end match) emojify-bench-matches)
  nil)

(defun emojify-bench-insert-mixed (emoji)
  ;; Repeat a 1 KiB record with mixed Japanese and ASCII, with two matches
  ;; per record in the emoji case. Keep the byte count the same for both.
  (let* ((paragraph "日本語の文章と ASCII text を同じ行で検索します。\n")
         (text (apply #'concat (make-list 12 paragraph)))
         (text (if emoji (concat text ":smile: 😀\n") text))
         (record (concat text (make-string (- 1024 (string-bytes text)) ?x)))
         (contents (apply #'concat (make-list 1024 record))))
    (insert contents)
    (string-bytes contents)))

(defun emojify-bench-extend-timer (original seconds repeat function &rest args)
  (apply original (if (and (equal seconds 1) (null repeat)) 600 seconds)
         repeat function args))

(defun emojify-bench-note-timeout (format-string &rest _)
  (when (equal format-string "Failed to display emojis under 1 second")
    (setq emojify-bench-timed-out t)))

(defun emojify-bench-scan (name fixture verify)
  (with-temp-buffer
    (let ((bytes (pcase fixture
                   ('short
                    (let ((line "ASCII text :smile: 😀\n"))
                      (dotimes (_ 500) (insert line))
                      (* 500 (string-bytes line))))
                   ('mixed (emojify-bench-insert-mixed nil))
                   ('mixed-emoji (emojify-bench-insert-mixed t)))))
      (princ (format "STATE %s chars %d bytes %d\n" name (buffer-size) bytes)))
    (when (equal emojify-bench-stop-before name)
      (throw 'emojify-bench-stop nil))
    (let ((emojify-bench-timed-out nil))
      (if verify
          (let ((emojify-bench-matches nil))
            (emojify-mode 1)
            (add-hook 'emojify-inhibit-functions #'emojify-bench-record-match nil t)
            (emojify-display-emojis-in-region (point-min) (point-max))
            (let ((expected (pcase fixture ('short 1000) ('mixed 0) ('mixed-emoji 2048))))
              (unless (and (not emojify-bench-timed-out)
                           (= (length emojify-bench-matches) expected))
                (error "%s recorded %d matches, expected %d (timeout %S)"
                       name (length emojify-bench-matches) expected emojify-bench-timed-out)))
            (emojify-bench-par name (nreverse emojify-bench-matches)))
        (let ((emojify-bench-stop-after nil))
          (emojify-bench-time name
            (emojify-mode 1)
            (emojify-display-emojis-in-region (point-min) (point-max)))))
      (when emojify-bench-timed-out
        (princ (format "STATE %s timeout\n" name)))
      (when (equal emojify-bench-stop-after name)
        (throw 'emojify-bench-stop nil)))))

(defun emojify-bench-run ()
  (let* ((emojify-bench-stop-before (getenv "EMOJIFY_BENCH_STOP_BEFORE"))
         (emojify-bench-stop-after (getenv "EMOJIFY_BENCH_STOP_AFTER"))
         (user-emacs-directory (expand-file-name "empty-user-dir/" emojify-bench-root)))
    (catch 'emojify-bench-stop (emojify-bench--run))))

(defun emojify-bench--run ()
  (when (getenv "EMOJIFY_BENCH_NO_GC")
    (setq gc-cons-threshold most-positive-fixnum
          gc-cons-percentage 1.0))
  (dolist (package '("emojify" "ht" "dash"))
    (let ((dir (expand-file-name package emojify-bench-root)))
      (unless (file-exists-p (expand-file-name (concat package ".elc") dir))
        (error "Run bench/emojify-fetch.sh first: %s" dir))
      (push dir load-path)))
  (princ (format "STATE json %S\n" (featurep 'json)))
  (emojify-bench-time "require-dash" (require 'dash))
  (emojify-bench-time "require-ht" (require 'ht))
  (emojify-bench-time "require-tar-mode" (require 'tar-mode))
  (emojify-bench-time "require-apropos" (require 'apropos))
  (emojify-bench-time "require-emojify" (require 'emojify))
  (setq emojify-emoji-styles '(unicode github)
        emojify-display-style 'image)
  (emojify-bench-time "emoji-data" (emojify-set-emoji-data))
  (princ (format "STATE regexps chars %S bytes %S\n"
                 (mapcar #'length emojify-regexps)
                 (mapcar #'string-bytes emojify-regexps)))
  (emojify-bench-time "global-mode" (global-emojify-mode 1))
  (let ((verify (getenv "EMOJIFY_BENCH_VERIFY")))
    (when verify
      (dolist (name '(emojify-emojis emojify--user-emojis
                      emojify-regexps emojify--user-emojis-regexp))
        (emojify-bench-par name (emojify-bench-canonical (symbol-value name)))))
    ;; Give validation and Callgrind time to finish the entire scan.
    (let ((extend (or verify (getenv "EMOJIFY_BENCH_NO_GC")))
          (only (getenv "EMOJIFY_BENCH_SCAN_ONLY")))
      (when extend
        (advice-add 'run-with-timer :around #'emojify-bench-extend-timer))
      (advice-add 'emojify-message :before #'emojify-bench-note-timeout)
      (unwind-protect
          (dolist (row '(("scan-500-lines" . short)
                         ("scan-1m-no-emoji" . mixed)
                         ("scan-1m-emoji" . mixed-emoji)))
            (when (or (null only) (equal only (car row)))
              (emojify-bench-scan (car row) (cdr row) verify)))
        (when extend
          (advice-remove 'run-with-timer #'emojify-bench-extend-timer))
        (advice-remove 'emojify-message #'emojify-bench-note-timeout)))))

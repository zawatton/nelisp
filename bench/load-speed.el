;;; load-speed.el --- Measure first-load machinery -*- lexical-binding: t; -*-

;; From the repository root, with GNU Emacs 31.1 and a baked runtime dump:
;;   LOAD_SPEED_NELISP=target/nelisp-dynamic emacs-31.1 -Q --batch \
;;     -l bench/load-speed.el -f load-speed-run
;; Set LOAD_SPEED_REPEATS to change the sample count (default 5).
;; Set LOAD_SPEED_DUMP to use a dump other than build/nemacs-runtime.dump.
;; LOAD_SPEED_DIR preserves the generated fixtures when supplied.
;; tiny.elc is the mean per load over 1,000 iterations in each fresh process.
;; All other rows measure the first load (50 consecutive files for vendor-mix).

(require 'bytecomp)

(defconst load-speed--root
  (expand-file-name ".." (file-name-directory load-file-name)))

(defconst load-speed--rows
  '("vendor-mix" "tiny.elc" "empty.el" "empty.elc" "triv.el" "triv.elc" "data.el" "data.elc"
    "funs.el" "funs.elc" "org-macs.el" "org-compat.elc" "whitespace.el"
    "char-table.elc" "char-fold.elc"))

;; Ordinary vendored libraries with a mix of definitions, options, and
;; constant data.  The order keeps selected dependencies before their users.
(defconst load-speed--mix
  '(ansi-color ansi-osc avoid bs char-fold color completion-preview dabbrev delsel
    dirtrack disp-table display-fill-column-indicator display-line-numbers
    dom ecomplete editorconfig-fnmatch elec-pair emacs-lock env epg-config
    ezimage face-remap files-x format-spec hex-util hi-lock hl-line iimage
    imenu ls-lisp mb-depth midnight minibuf-eldef misc novice paren
    password-cache pulse rect repeat rot13 skeleton sort soundex
    tabify tempo time-stamp type-break windmove xdg))

(defun load-speed--vendor-directory ()
  (expand-file-name "vendor/emacs-lisp/org" load-speed--root))

(defun load-speed--compile (file)
  (unless (byte-compile-file file)
    (error "Byte compilation failed for %s" file)))

(defun load-speed-generate (directory)
  "Write source and GNU byte-compiled fixtures under DIRECTORY."
  (make-directory directory t)
  (dolist (kind '(empty triv data funs))
    (let ((file (expand-file-name (format "%s.el" kind) directory)))
      (with-temp-file file
        (insert ";;; -*- lexical-binding: t; -*-\n")
        (pcase kind
          ('triv
           (dotimes (i 2000)
             (insert (format "(setq ld-v%d %d)\n" i i))))
          ('data
           (dotimes (i 200)
             (insert (format "(defconst ld-c%d '(" i))
             (dotimes (j 50)
               (insert (format "(s%d %d \"%02d\" %d.25)"
                               j j j (+ i j))))
             (insert "))\n")))
          ('funs
           (dotimes (i 500)
             (insert (format "(defun ld-f%d (x)\n  \"Add %d to X and return the result for this load fixture.\"\n  (+ x %d))\n"
                             i i i))))))
      (let ((byte-compile-warnings '(not free-vars)))
        (load-speed--compile file))))
  (let ((file (expand-file-name "tiny.el" directory)))
    (with-temp-file file
      (insert ";;; -*- lexical-binding: t; -*-\n"
              "(setq ld-tiny-value 1)\n"
              "(setq ld-tiny-value 2)\n"))
    (let ((byte-compile-warnings '(not free-vars)))
      (load-speed--compile file)))
  (let ((table (make-char-table nil))
        (file (expand-file-name "char-table.el" directory))
        (print-circle t))
    (dotimes (i 3000)
      (set-char-table-range table (+ #x1000 (* i 3))
                            (format "文字テーブル-%04d" i)))
    (with-temp-file file
      (insert ";;; -*- lexical-binding: t; -*-\n(defvar ld-char-table '")
      (prin1 table (current-buffer))
      (insert ")\n"))
    (load-speed--compile file))
  (let ((load-path (cons (load-speed--vendor-directory) load-path)))
    (dolist (name '("org-macs.el" "org-compat.el"))
      (copy-file (expand-file-name name (load-speed--vendor-directory))
                 (expand-file-name name directory) t))
    (load-speed--compile (expand-file-name "org-compat.el" directory)))
  (copy-file (expand-file-name "../whitespace.el" (load-speed--vendor-directory))
             (expand-file-name "whitespace.el" directory) t)
  (let* ((vendor (file-name-directory (directory-file-name (load-speed--vendor-directory))))
         (mix-directory (expand-file-name "mix" directory))
         (load-path (cons vendor load-path))
         compiled)
    (make-directory mix-directory t)
    (dolist (name load-speed--mix)
      (let* ((basename (concat (symbol-name name) ".el"))
             (destination (expand-file-name basename mix-directory)))
        (copy-file (expand-file-name basename vendor) destination t)
        (load-speed--compile destination)
        (push (concat destination "c") compiled)))
    (copy-file (expand-file-name "char-fold.elc" mix-directory)
               (expand-file-name "char-fold.elc" directory) t)
    (with-temp-file (expand-file-name "vendor-mix" directory)
      (prin1 (nreverse compiled) (current-buffer)))))

(defun load-speed--driver (directory)
  "Write the code each fresh timing process loads."
  (let ((file (expand-file-name "measure.el" directory)))
    (with-temp-file file
      (insert
       ";;; -*- lexical-binding: t; -*-\n"
       "(defvar load-garbage-collect-interval)\n(defvar load-no-native)\n"
       "(defun load-speed--measure ()
(let* ((file (getenv \"LOAD_SPEED_FILE\"))
       (mode (getenv \"LOAD_SPEED_MODE\"))
       (load-path (cons (getenv \"LOAD_SPEED_VENDOR\") load-path))
       (mix (equal (file-name-nondirectory file) \"vendor-mix\"))
       (files (if mix
                  (with-temp-buffer
                    (insert-file-contents file)
                    (goto-char (point-min))
                    (read (current-buffer)))
                (list file)))
       (iterations (string-to-number (or (getenv \"LOAD_SPEED_ITERATIONS\") \"1\")))
       (gc-cons-threshold most-positive-fixnum)
       (load-garbage-collect-interval nil)
       (load-no-native t)
       forms start)
  (cond
   ((equal (file-name-nondirectory file) \"org-macs.el\")
    (require 'cl-lib) (require 'format-spec) (require 'subr-x)
    (unless (fboundp 'version<) (require 'version)))
   ((equal (file-name-nondirectory file) \"org-compat.elc\")
    (require 'cl-lib) (require 'seq) (require 'org-macs))
   (mix
    (dolist (dependency '(cl-lib subr-x electric image ring))
      (require dependency))))
  (when (and (member (file-name-nondirectory file) '(\"org-macs.el\" \"org-compat.elc\" \"whitespace.el\"))
             (featurep (intern (file-name-base file))))
    (error \"Fixture feature is already loaded: %s\" file))
  (when (equal mode \"eval\")
    (dolist (input files)
      (let ((load-file-name input)
            (coding-system-for-read
             (if (equal (file-name-extension input) \"elc\") 'utf-8-emacs 'utf-8))
            input-forms)
        (with-temp-buffer
          (insert-file-contents input)
          (goto-char (point-min))
          (condition-case nil
              (while t (push (read (current-buffer)) input-forms))
            (end-of-file nil)))
        (push (cons input (nreverse input-forms)) forms)))
    (setq forms (nreverse forms)))
  (let ((count (apply #'+ (mapcar (lambda (input) (length (cdr input))) forms))))
    ;; Warm the clock and the eval entry point before either timed region.
    (setq start (float-time))
    (eval nil t)
    (if (equal mode \"eval\")
        (let ((load-in-progress t))
          (setq start (float-time))
          (dotimes (_ iterations)
            (dolist (input forms)
              (let ((load-file-name (car input)))
                (dolist (form (cdr input)) (eval form t))))))
      (setq start (float-time))
      (when (equal mode \"load\")
        (dotimes (_ iterations)
          (dolist (input files) (load input nil t t)))))
    (princ (format \"LOAD-SPEED %.6f %d\\n\"
                   (* 1000 (- (float-time) start)) count)))))
"))
    ;; The driver must not expand its own loops inside the timed interval.
    (load-speed--compile file)
    (byte-compile-dest-file file)))

(defun load-speed--sample (command driver file mode)
  (let ((process-environment (copy-sequence process-environment))
        (gnu (equal (cadr command) "-Q"))
        ;; Amortize the timing driver and exercise fixed reload bookkeeping.
        (iterations (if (equal (file-name-nondirectory file) "tiny.elc") 1000 1)))
    (setenv "LOAD_SPEED_FILE" file)
    (setenv "LOAD_SPEED_MODE" mode)
    (setenv "LOAD_SPEED_VENDOR" (load-speed--vendor-directory))
    (setenv "LOAD_SPEED_ITERATIONS" (number-to-string iterations))
    (with-temp-buffer
      (let* ((dump (and (not gnu)
                        (or (getenv "LOAD_SPEED_DUMP")
                            (expand-file-name "build/nemacs-runtime.dump" load-speed--root))))
             (args (append (cdr command)
                           (if gnu
                               (list "-l" driver "-f" "load-speed--measure")
                             (list "--cold-load-from" dump "--eval"
                                   (format "(progn (nemacs-runtime-dump-reinit) (load %S nil t t) (load-speed--measure) (kill-emacs 0))"
                                           driver)))))
             (status (apply #'call-process (car command) nil (list t t) nil args)))
        (goto-char (point-min))
        (unless (and (eq status 0)
                     (re-search-forward "^LOAD-SPEED \\([0-9.]+\\) \\([0-9]+\\)$" nil t))
          (error "%s %s %s failed (%S): %s"
                 (car command) file mode status (buffer-string)))
        (cons (/ (string-to-number (match-string 1)) iterations)
              (string-to-number (match-string 2)))))))

(defun load-speed--median (samples)
  (let* ((sorted (sort samples #'<))
         (size (length sorted)))
    (/ (+ (nth (/ (1- size) 2) sorted) (nth (/ size 2) sorted)) 2.0)))

(defun load-speed-run ()
  "Generate fixtures and compare NeLisp and GNU first-load wall times."
  (let* ((saved (getenv "LOAD_SPEED_DIR"))
         (directory (if saved (expand-file-name saved)
                      (make-temp-file "load-speed-" t)))
         (repeats (string-to-number (or (getenv "LOAD_SPEED_REPEATS") "5")))
         (gnu (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch"))
         (nelisp (list (expand-file-name (or (getenv "LOAD_SPEED_NELISP")
                                            "target/nelisp-dynamic")
                                        load-speed--root))))
    (unless (> repeats 0) (error "LOAD_SPEED_REPEATS must be positive"))
    (unwind-protect
        (progn
          (load-speed-generate directory)
          (let ((driver (load-speed--driver directory)))
            (princ "file\truntime\tforms\tload-ms\teval-ms\tmachinery-ms\n")
            (dolist (name load-speed--rows)
              (let ((file (expand-file-name name directory)))
                (dolist (command (list gnu nelisp))
                  (let (loads evals forms)
                    (dotimes (_ repeats)
                      (push (car (load-speed--sample command driver file "load")) loads)
                      (let ((sample (load-speed--sample command driver file "eval")))
                        (push (car sample) evals)
                        (setq forms (cdr sample))))
                    (let ((load-ms (load-speed--median loads))
                          (eval-ms (load-speed--median evals)))
                      (princ (format "%s\t%s\t%d\t%.3f\t%.3f\t%.3f\n"
                                     name (if (eq command gnu) "GNU" "NeLisp")
                                     forms load-ms eval-ms (- load-ms eval-ms))))))))))
      (unless saved (delete-directory directory t)))))

;;; load-speed.el ends here

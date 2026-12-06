;;; load-tier-e0.el --- Measure exact source and bytecode loads -*- lexical-binding: t; -*-

;; Prepare by loading this driver with LOAD_TIER_ACTION=compile, using the
;; same LOAD_TIER_DIR for both engines and separate LOAD_TIER_OUTPUT dirs.
;; Set LOAD_TIER_FILE to one library name for an isolated compile.
;; For timing, run in fresh batch processes with LOAD_TIER_ACTION=measure,
;; LOAD_TIER_SUITE=core, packages, or baseline and LOAD_TIER_SUFFIX=.el or .elc.
;; The baseline runs the steady-state workloads without explicit reloads.
;; Native-enabled GNU can also use LOAD_TIER_ACTION=compile-native and .eln.
;; LOAD_TIER_OMIT can drop one library from the timing cohort.
;; In NeLisp, use the baked runtime after nemacs-runtime-dump-reinit and set
;; LOAD_TIER_PINS to the absolute path of tools/ai/compall-baked-pin.txt.
;; Stage LOAD_TIER_DIR from vendor/emacs-lisp and include org-loaddefs.el
;; and org-version.el beside org.el in both input and output directories.
;; The core suite measures post-startup reloads.

(defvar nelisp--fx-table)
(defvar org-inhibit-startup)
(declare-function nelisp-nc--closure-list "../scripts/nelisp-fxir-native-install" (fn))

(defconst load-tier-e0--core
  '("subr" "cl-lib" "cl-macs" "custom" "subr-x" "rx"))

(defconst load-tier-e0--packages
  '("calendar" "ibuffer" "package" "python" "vc" "org" "org-agenda"))

(defun load-tier-e0--path (name suffix directory)
  (expand-file-name (concat name suffix) directory))

(defun load-tier-e0--native-gnu-p ()
  (and (not (fboundp 'nelisp-nc--closure-list))
       (fboundp 'native-comp-available-p)
       (native-comp-available-p)))

(defun load-tier-e0--compile (directory output native)
  (when (and native (not (load-tier-e0--native-gnu-p)))
    (error "Native compilation requires native-enabled GNU Emacs"))
  (require 'bytecomp)
  (let* ((names (append load-tier-e0--core load-tier-e0--packages))
         (selected (getenv "LOAD_TIER_FILE"))
         (byte-compile-dest-file-function
         (lambda (file)
           (expand-file-name (concat (file-name-nondirectory file) "c") output)))
         (inhibit-modification-hooks t))
    (when selected
      (unless (member selected names)
        (error "Unknown load-tier library %s" selected))
      (setq names (list selected)))
    (dolist (name names)
      (condition-case err
          (let* ((source (load-tier-e0--path name ".el" directory))
                 (result (if native
                             (native-compile source
                                             (load-tier-e0--path name ".eln" output))
                           (byte-compile-file source))))
            (princ (format "compile %s %S\n" name result))
            (when (and (not native) (null result))
              (let ((log (get-buffer byte-compile-log-buffer)))
                (when log
                  (with-current-buffer log
                    (princ (buffer-substring-no-properties
                            (max (point-min) (- (point-max) 3000))
                            (point-max))))))))
        (error (princ (format "compile-error %s %S\n" name err)))))))

(defun load-tier-e0--forms (path)
  (with-temp-buffer
    (insert-file-contents path)
    (goto-char (point-min))
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file (nreverse forms))))))

(defun load-tier-e0--expand (files)
  (dolist (forms files)
    (dolist (form forms)
      (macroexpand-all form))))

(defun load-tier-e0--native-row-p (name)
  (let* ((function (and (fboundp name) (symbol-function name)))
         (closure (and function (nelisp-nc--closure-list function)))
         (row (and (eq (car-safe closure) 'closure)
                   (gethash (nthcdr 3 closure) nelisp--fx-table))))
    (and (vectorp row) (integerp (aref row 1)) (<= (aref row 1) -16))))

(defun load-tier-e0--active-pins ()
  (when (and (fboundp 'nelisp-nc--closure-list) (getenv "LOAD_TIER_PINS"))
    (with-temp-buffer
      (insert-file-contents (getenv "LOAD_TIER_PINS"))
      (let (pins)
        (dolist (line (split-string (buffer-string) "\n" t))
          (unless (string-prefix-p "#" line)
            (let ((name (intern line)))
              (when (load-tier-e0--native-row-p name)
                (push (cons name (symbol-function name)) pins)))))
        (nreverse pins)))))

(defun load-tier-e0--measure (directory output names suffix)
  (unless (member suffix '(".el" ".elc" ".eln"))
    (error "Expected LOAD_TIER_SUFFIX=.el, .elc, or .eln"))
  (when (and (equal suffix ".eln") (not (load-tier-e0--native-gnu-p)))
    (error "This corpus requires native-enabled GNU Emacs for .eln timing"))
  (let ((omitted (getenv "LOAD_TIER_OMIT")))
    (when omitted
      (unless (member omitted names)
        (error "Unknown library in this cohort: %s" omitted))
      (setq names (remove omitted names))))
  (let ((paths (mapcar (lambda (name)
                         (load-tier-e0--path name suffix
                                            (if (equal suffix ".el") directory output)))
                       names))
        ;; The explicit suffix selects the measured file.  Keep lookup of
        ;; its dependencies on the same policy across all three cases.
        (load-no-native t)
        (load-prefer-newer nil)
        (gc-cons-threshold most-positive-fixnum)
        (total 0.0)
        (pins (load-tier-e0--active-pins))
        failed)
    (while paths
      (let ((name (pop names))
            (path (pop paths))
            (start (float-time)))
        (condition-case err
            (progn
              (load path nil t t)
              (let ((elapsed (- (float-time) start)))
                (setq total (+ total elapsed))
                (princ (format "load %s %.6f\n" name elapsed))))
          (error (setq failed t)
                 (princ (format "load-error %s %S\n" name err))))))
    (when pins
      (let (replaced missing)
        (dolist (pin pins)
          (let ((name (car pin)))
            (unless (load-tier-e0--native-row-p name)
              (if (and (fboundp name) (eq (symbol-function name) (cdr pin)))
                  (push name missing)
                (push name replaced)))))
        (princ (format "pins-before %d pins-replaced %S pins-missing-row %S\n"
                       (length pins) (nreverse replaced) (nreverse missing)))))
    (unless failed
      (princ (format "load-total %.6f\n" total))
      (require 'macroexp)
      (require 'ibuffer)
      (let* ((files '("rx" "cl-macs" "ibuffer"))
             (forms (mapcar (lambda (name)
                              (load-tier-e0--forms
                               (load-tier-e0--path name ".el" directory)))
                            files)))
        (load-tier-e0--expand forms)
        (let ((start (float-time)))
          (dotimes (_ 2)
            (load-tier-e0--expand forms))
          (princ (format "expand %.6f %d\n" (- (float-time) start)
                         (* 2 (apply #'+ (mapcar #'length forms)))))))
      (require 'cl-extra)
      (require 'org)
      (with-temp-buffer
        (dotimes (index 30)
          (insert (format "* TODO Heading %d :tag:\nA *bold* [[https://example.org][link]].\n"
                          index)))
        (let ((org-inhibit-startup t))
          (org-mode))
        ;; Batch mode can leave font-lock-mode off, making flush a no-op.
        (font-lock-ensure)
        (let ((start (float-time)))
          (dotimes (_ 5)
            (font-lock-fontify-region (point-min) (point-max)))
          (let ((elapsed (- (float-time) start)))
            (unless (get-text-property (point-min) 'face)
              (error "Org heading has no face after fontification"))
            (princ (format "org-fontify %.6f\n" elapsed))))))))

(let ((directory (getenv "LOAD_TIER_DIR"))
      (output (getenv "LOAD_TIER_OUTPUT")))
  (pcase (getenv "LOAD_TIER_ACTION")
    ("compile" (load-tier-e0--compile directory output nil))
    ("compile-native" (load-tier-e0--compile directory output t))
    ("measure"
     (load-tier-e0--measure directory output
                            (pcase (getenv "LOAD_TIER_SUITE")
                              ("core" load-tier-e0--core)
                              ("packages" load-tier-e0--packages)
                              ("baseline" nil)
                              (_ (error "Expected LOAD_TIER_SUITE=core, packages, or baseline")))
                            (getenv "LOAD_TIER_SUFFIX")))
    (_ (error "Expected LOAD_TIER_ACTION=compile, compile-native, or measure"))))

;;; load-tier-e0.el ends here
